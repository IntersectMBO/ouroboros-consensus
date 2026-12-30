# LeiosDB

LeiosDB stores Leios endorser blocks (EBs) and their transactions.
Its SQLite backend keeps them in two files, called partitions:

- **Volatile partition** stores fresh EB announcements, bodies and transaction that the node downloads or forges.
- **Immutable partition** stores complete EBs (and their closure transactions) that a certificate on the immutable chain refers to.

The EBs and their closures are copied from the volatile to the immutable partition when the blocks certifying them become older than [`k`](../references/glossary.md#security-parameter) (the Praos security parameter). See also the [ImmutableDB](../references/glossary.md#chaindb) glossary entry.

## LeiosFetch readers

Each LeiosFetch server opens its own reader for the session because the `LeiosDbReader` API forbids concurrent use of a reader.
The server borrows SQLite connections only while reading an EB body or a batch of transactions.
The SQLite backend opens pairs of connections on demand, one connection per partition.
All LeiosFetch servers using the same LeiosDB handle share a pool.
We use the default single stripe in `resource-pool` so any server can borrow any idle pair.
Borrowing both connections lets a lookup retry a volatile miss in the immutable partition if promotion overtakes it.
The server returns the pair before sending the reply, so a slow peer cannot hold it while waiting on the network.

### Safe reuse across threads

Different server threads can use the same SQLite connection pair in succession. Safe reuse depends on three guarantees.

1. **Exclusive checkout.** `Data.Pool.withResource` gives one lookup exclusive use of the pair for the entire operation. This prevents another lookup from interleaving SQL statements with an open transaction.
2. **Complete reads.** The `direct-sqlite` functions `columnBlob` and `blobRead` already return `ByteString`s backed by Haskell-managed memory. The bytes remain valid after the pair returns to the pool, so pooling requires no extra copy. The reader finalizes its statements, closes its blob handles and commits each read transaction before returning successfully. The `LeiosDbReader` API exposes no transaction or cursor to the caller.
3. **Failure isolation.** If an exception escapes a lookup while it holds a pair, the pool discards both connections and frees the slot. This covers cancellation and failures of `COMMIT` or `ROLLBACK`, so the next borrower cannot inherit an unfinished transaction. The pool opens a replacement pair on demand.

### Pool size

LeiosDB sets the pool limit when the database opens, allowing one pair for each of the first four RTS capabilities and one more for every two additional capabilities.
For example, `-N4` allows four pairs and `-N8` allows six.
At `-N28` and above, the limit stays at 16 pairs (32 SQLite connections) to bound the pool's file descriptor and page cache costs even on large nodes.

- Each connection typically uses one file descriptor for the database and one for its write-ahead log (WAL). That gives a budget of about 64 additional file descriptors for the pool.
- Each connection has a private page cache. SQLite's [default suggested cache limit](https://www.sqlite.org/pragma.html#pragma_cache_size) of 2,000 KiB per connection gives a total of 62.5 MiB across 32 connections. SQLite allocates cache pages on demand. Other SQLite memory use is outside this budget.

When all pairs are busy and the pool has reached its limit, further LeiosFetch lookups wait.
Chain selection, voting, forging and local ChainSync use dedicated readers and never wait for a pair from this pool.

### Idle connections and shutdown

Pairs become eligible for cleanup after five minutes of inactivity.
This lets servers reuse connections across gaps between EBs while freeing descriptors and page caches on nodes that rarely serve peers.

Callers should finish using readers and writers before closing LeiosDB.
Closing the handle or releasing its resource registry calls `destroyAllResources`, which closes idle pairs on a best-effort basis and ignores synchronous close errors.
It neither waits for active lookups nor prevents further checkouts.
A pair returned after cleanup is subject to the usual idle timeout.

## Database schema

Both partitions have one table, `ebs`, with one row for each pair of slot and EB hash that an announcement named.
Announcements that name the same pair share the row.
Each row holds the whole EB:

- `txWritten` is a byte per transaction the body lists, set once the transaction is written.
- `txBounds` is where each transaction is in the closure: n + 1 positions as 32-bit big-endian words, transaction `i` being the closure's bytes from position `i` up to position `i + 1`, and the last position the closure's size. For two transactions of 64 and 1024 bytes, it is the 12 bytes `00000000 00000040 00000440`: the first spans bytes 0 to 63, the second bytes 64 to 1087.
- `body` is the body in the bytes it was received in.
- `txs` is the closure: the bytes of the EB's transactions, concatenated.

The table is fully denormalized; we're essentially using SQLite only for its durability and concurrency control.
A transaction that belongs to two EBs is stored twice, and an EB announced at several slots is stored at each.
The worst case, every slot naming a different EB, shares nothing anyway, so the partition's size depends only on how many points it holds, however often EBs repeat.
And reads and writes touch one row, with no joins.

The columns go from small to large, as reading one walks the overflow pages of every column before it.
Once its body is written, a row changes only through SQLite's incremental blob API: an `UPDATE` reads, and may rewrite, the whole row.

## Volatile partition

```mermaid
erDiagram
    ebs {
        INTEGER ebSlot PK
        BLOB ebHashBytes PK
        BLOB txWritten "a byte per tx, set once written"
        BLOB txBounds "n + 1 u32 positions in txs"
        BLOB body "as received"
        BLOB txs "zeroes until written"
    }
```

- When an EB body arrives at a point, the point's row is inserted, with a closure and markers of zeroes. Points share nothing, even when they name the same EB: the LeiosFetch fetches and writes each on its own, so one point's writes never need to touch other points' rows. In the same SQL transaction that writes the body, whichever of its Cardano transactions the node holds at another point, of this EB or another, are copied from there, the caller naming that point, each only if its bytes hash and length match the body's claim.
- Each transaction write fills its transactions in place, in the point's row, through SQLite's incremental blob API, and sets their bytes in `txWritten` the same way. A transaction is dropped if the body is not stored, its offset is not in the body, or its size is not the declared one. LeiosDB does not track whether an EB is complete: the fetch logic, which requested the transactions, knows that. A read tells which transactions are written from `txWritten`, without reading their bytes.
- Only at startup, to seed what the node holds, does LeiosDB judge completeness: a point is complete if each of its transactions is marked written, or, for a point read from the immutable partition, if that holds it. This scan decodes no body and checks no hash for it, since hashes were confirmed when the transactions were originally written.
- Reads take the row at the requested point: in the immutable partition if the point is older than the promoted slot (see below), else in the volatile one, and never fall back to the other. A read of the volatile partition that a promotion and a collection overtook, deleting the row after the read chose the partition, reads the immutable one instead, which that promotion filled.
- LeiosFetch serves a body by only reading `body`. LeiosFetch serves requested transactions once per contiguous run of requested offsets, for each: it reads that run's slice out of `txBounds`, then reads the slice from `txs`. Neither task re-decodes the body's bytes.
- Resolving the closure, for voting and applying, splits `txs` at `txBounds`. Checking the transactions against the body's hashes is the caller's.

There is no index but the primary key: `(ebSlot, ebHashBytes)` serves the lookups by point, local fills included, the garbage collection's scan by slot, and finding the newest promoted point. The blob API opens a row by its implicit rowid.

### Promotion and garbage collection

Before the ChainDB appends blocks to the ImmutableDB, it promotes the EBs they certify: it copies each into the immutable partition, at its certified point, in one transaction.
It then advances the promoted slot to the slot of the newest of those blocks, even if they certify nothing.
Only reads of a point older than the promoted slot go to the immutable partition, and every point there that the immutable chain certifies is promoted.
An EB the immutable partition holds already is not copied again: a crash can lose the volatile writes that completed it, and nothing fetches them again.
So every block in the ImmutableDB has the EB it certifies in the immutable partition.
A crash before the blocks are appended leaves only the EBs copied, and the next start copies them again.
An EB whose closure is incomplete fails the promotion, and the node stops: ChainSel adopts a block certifying an EB only once the EB's closure is complete.

Neither the ImmutableDB nor the LeiosDB syncs its writes to disk, so a power loss can drop the newest writes of either, and leave the ImmutableDB with a block certifying an EB that the immutable partition lacks.
After such an unclean shutdown, the ImmutableDB validates all its chunks when it opens, and checks each block against its predecessor: it truncates before the first block that certifies an EB the immutable partition does not hold, and the node fetches the blocks after it again.
Whenever the ChainDB opens, before anything reads the LeiosDB, it truncates the immutable partition to the ImmutableDB tip: it deletes the EBs announced at or after the tip's slot, which no block of the ImmutableDB certifies, and sets the promoted slot to it.
So the immutable partition does not run ahead of the ImmutableDB either, after a crash between a promotion and the appends of its blocks, a truncation of the ImmutableDB, or a row lost from the middle of the partition.
An EB it deletes that the volatile partition still holds is promoted again, and any other is fetched again.

A garbage collection deletes the rows before the promoted slot, in writer jobs of a bounded number of rows each, so the writes queued meanwhile wait for one job at most.
So it never deletes a row that reads still go to, nor one that a promotion still needs.
The point and body writes of a point before the promoted slot are dropped, as a collection would delete them anyway: such a point is promoted or not certified, and the fetch logic ignores announcements older than the ImmutableDB tip.

The promoted slot is kept in memory only, and goes back only when the ChainDB opens and truncates the immutable partition.
Until then it is the one after the newest point in the immutable partition, which the primary key finds without a scan.

## Immutable partition

The immutable partition has the same `ebs` table.
Promotion copies only EBs whose certificate is on the chain, and only once each of their transactions is written, and GC never removes EBs from this partition.
Thus every row holds its whole EB, and its `txWritten` is all set: redundant, but kept so both partitions share one schema.
