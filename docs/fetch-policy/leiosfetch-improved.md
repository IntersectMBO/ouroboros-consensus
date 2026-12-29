# Progressive hedging in LeiosFetch

A body or TX job gets one request while its source is making progress.
If the next reply from that peer is late, all work behind it can be
reassigned. One new responsive source is enough to stop further copies.
If that source also stalls, another copy may be useful.

## Follow one request

1. **Choose work** in [Decision.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Decision.hs).
   `assignRequestsObserved` keeps the certified, recent and old tiers.
   It filters offers by the missing half and skips completed points.
   Within a closure, prefer untouched jobs, then jobs with the fewest
   copies. Break ties randomly. One request carries one job.
2. **Reserve credit** in [RequestState.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/RequestState.hs).
   Queued work counts immediately. If a job could fit a peer's whole TX
   budget but cannot fit the remainder, stop assigning TXs to that peer
   this pass. It can still fetch bodies. If another peer takes that job,
   wake the loop to reconsider the unused credit.
3. **Check again before sending** in [Runtime.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Runtime.hs).
   The client discards an unsent request if the point lost focus,
   the job finished, or a worker already has the body in preparation.
   It also checks whether another peer with a copy is making progress.
   If so, the client discards its own unsent request and returns the
   credit in the same STM transaction. With two such queued copies,
   whichever client checks second sees the first release.
4. **Observe the FIFO** in [NodeToNode/LeiosFetch.hs](../../ouroboros-consensus-diffusion/src/ouroboros-consensus-diffusion/Ouroboros/Consensus/Network/NodeToNode/LeiosFetch.hs).
   `runLeiosFetchClient` uses the network driver's send and receive
   observations. Only the oldest outstanding reply can trigger a stall.
   The original request stays on the wire and keeps its credit.
5. **Process the reply** in [Client/Replies.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Client/Replies.hs).
   A complete wire reply unblocks the peer. The next reply cannot expire
   while our handler is busy. When one copy completes a job, another
   already sent copy still uses its own credit until its handler returns
   or its client withdraws.

## If a peer recovers before dispatch

Suppose A owes us X followed by Y. While X is overdue we queue a
second request for Y at B. If A replies to X before we dispatch B's
request, discard the unsent copy. This saves B's upload if Y follows
promptly. If A stalls again, we must wait until Y itself is overdue
before asking B again. A request already on the wire stays there.

## When is a reply late?

[Timing.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Timing.hs)
freezes the service allowance at reservation. The RTT allowance is 1.5
times the latest valid KeepAlive sample on this connection, capped at
500 ms. A missing or invalid sample, or one older than 30 s, gets 500 ms.

For each request, compute two times and take the later one.

* Send return time plus the RTT allowance
* Previous reply handler return time, if any

Add the larger of the transfer and startup allowances to that time.
The transfer estimate uses the requested payload size.
The startup term allows for the initial congestion window on a cold
pipeline. Time behind earlier replies can absorb the transit allowance.

Decoding input locally defers expiry. If the decoder needs more bytes,
the original deadline applies again. On a complete message, trailing
input protects the next decoder too. The existing 60 s driver limit
still applies. The loop wakes on new work, credit or deadlines, with a
500 ms idle fallback and the existing 20 ms minimum between pass starts.

## Which peer?

Body requests retain peer order. For TXs, prefer a lower recent stall
score, then the earliest closure offer, then peer order. Only an overdue
TX head whose job is still needed can add a penalty. A copy already in a
local reply handler suppresses the penalty. The score halves every ten
minutes and is forgiven at 0.5 or below. Recovery immediately
prevents new hedges of that peer's other requests. A poor score alone never
disqualifies a peer.

## Local delays and disconnection

* A TX reply stays with its client through database enqueue and settlement.
  While the client waits, a slow local write cannot trigger a hedge of the
  job or its followers. If the client leaves, the job may be requested
  again, even if the database already accepted the bytes.
* The client checks a body before handing it off. Two workers look for
  local TXs and wait for the write that determines which offsets are
  still missing. Two more bodies can wait in the queue. Submitting to a
  full queue blocks the client outside the outstanding-state lock.
  Queuing and claiming the point are atomic. A queued body survives
  peer loss. The worker rechecks for pruning or a competing acquisition.
* When a hot peer is demoted, the client stops taking work as soon as
  it starts draining its pipeline. Other peers can take over while the
  remaining replies are being discarded.
* The node registry cancels the body workers on shutdown without
  draining queued bodies. Announcement processing, forging, cache and database
  semantics remain unchanged. A pending local forge write can still race
  a fetch of the same point.

## Tuning

Set `srnLeiosFetchConfig` to `Nothing` for the defaults or supply a
`LeiosFetchStaticEnv`. [Config.hs](../../ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Config.hs)
checks the settings at kernel startup.

| Setting | Default |
| --- | ---: |
| TX payload credit per ordinary or big-ledger peer, set separately | 262,144 B |
| Body requests per peer | 4 |
| TX job packing target | 20,000 B |
| TX count limit per job | 20,000 |
| Minimum service rate | 300,000 bit/s |

A transaction larger than the packing target occupies a job of its own.
The shared request bound stays fixed at 150, including zero-byte jobs.
The initiator mux limit remains 60,000,000 B before its safety margin.

## Tracing

`leiosFetchClientTracer` reports stalls and recoveries, penalties, hedge
admissions, body write acceptance and closure summaries. Enable
`leiosFetchDetailTracer` separately for request-level events. Match
events by node, `invocation` and `ordinal`. Use their captured times
because the client, coordinator and workers can log in different orders.

* `HedgeOpened` counts an extra request **queued** for a stalled head
  or a follower behind it. Look for `Transition` with phase
  `FetchDispatchCommitted` or `FetchObsoleteSkipped` to distinguish a
  dispatch from a request discarded before sending. Use mux or server
  traces to measure actual egress.
* `FetchReplyReceived` records the read containing the final byte.
  `FetchHandlerStarted` can be later, even for two replies in one read.
  `HeadActivated` reports the service start and deadline used for expiry.
* `BodyWinner` and `FetchWriterAccepted` mark submission to the writer.
  `FetchReceiptSettled` follows the write and local bookkeeping.
  `FetchResourceSettled` marks credit release. A TX handler waits for
  its write. A body handler can return credit as soon as a worker or
  its queue accepts the body.
* `BlockAcquired` and `BlockTxsAcquired` are emitted at settlement.
  Their `age` uses the slot-relative time at intake of the winning
  reply or forged block, before local storage work.
* `TxsArrived` classifies duplicates against the cache when the write
  lands. A late reply for a completed job counts as extra immediately.
* `ClosureSummary` counts each acquired TX offset once. Local bytes
  include fills, mempool hits and transactions supplied by our forge.
  Only validated TX jobs count towards network bytes. Omit the summary
  if database promotion has passed the point, since writes there can
  finish without storing anything. This check only affects tracing.
  Jobs partition the missing offsets, so only the reply removing each
  job contributes. Completion and pruning both drop the counters.
