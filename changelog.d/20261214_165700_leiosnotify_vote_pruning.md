### Breaking

- `LeiosNotifyPeerState` groups `lnpsVotes` by slot in `LeiosNotifySlotVotes`
  buckets and gains `lnpsVotesPrunedAt`. `leiosDeadlinePruner` takes the
  registered LeiosNotify client states. `pruneLeiosNotifyToImmTip` now returns
  `m ()` instead of `STM m ()`.
- `LeiosNotifySlotVotes.lnsvSeats` uses `LeiosSeatSet`, an abstract newtype over
  `IntSet` representing `Set LeiosSeatId`. Construct it with `emptyLeiosSeatSet`
  and `insertLeiosSeat`; the constructor is private so indices remain in the
  `Word16` range.

### Non-Breaking

- Prune each LeiosNotify peer's vote dedup records once that slot's vote
  receive deadline, including `voteLateGrace`, has passed, without waiting for
  the immutable tip to advance. Keep immutable-tip pruning of those records as
  well. Preserve duplicate rejection through the deadline and prevent concurrent
  announcement validation or an older receive timestamp from restoring forgotten
  records.
- Run per-peer deadline pruning and immutable-tip pruning in separate STM
  transactions to avoid contention across peers. Keep global announcement and
  certificate pruning together in one STM transaction so their cutoffs advance
  atomically.
- Pack dense seat indices into `IntSet` bitmap leaves to reduce the heap size
  and object count while preserving exact duplicate detection.

Within the receive-deadline retention window, estimated total live seat-set
storage across all upstream peers (including the ~25x peer factor) is:

| Scenario | Before (`Set`) | After (`IntSet`) |
| --- | --- | --- |
| Average | ~5.6 MB / 200,000 objects | ~0.10 MB / 3,100 objects |
| Very conservative stochastic bound | ~280 MB / 10 million objects | ~4.9 MB / 155,000 objects |

These layout estimates assume full committee turnout on 64-bit GHC and unshared
boxed seat IDs before this change. They exclude outer slot maps and deadlines.
