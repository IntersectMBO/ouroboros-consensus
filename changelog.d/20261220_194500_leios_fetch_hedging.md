### Breaking

- `StdRunNodeArgs` gains `srnLeiosFetchConfig`. Supply `Nothing` for the
  defaults. When constructing `NodeKernelArgs` directly, set `leiosFetchConfig`
  to `defaultLeiosFetchStaticEnv` or an override. The default is now a value.
- The LeiosFetch client, peer registration and request APIs now use an
  explicit runtime. `Decision.assignRequests` replaces `leiosFetchLogicIteration`
  and `LeiosBlockTxsRequest` carries one job with its ID. Client integration
  requires network driver observations and connection-local KeepAlive RTTs.
- `Tracers` gains `leiosFetchDetailTracer`. Use `nullTracer` to suppress
  detailed events. Direct users of `LeiosFetchClientContext` must set
  `lfcDetailTracer` and pass the context to `runLeiosFetchClient`.
  `TraceLeiosFetchClientEvent` gains policy and closure events.
- `LeiosDbWriter` gains `writerPromotedSlot`, an in-memory read used to
  suppress unconfirmed payload summaries. A mock without promotion
  can supply `pure (SlotNo 0)`.

### Non-Breaking

- Request another copy of a body or transaction job only when all of its
  sources with outstanding requests have stalled. Limit queued and sent
  requests together. Prefer closure sources with fewer recent TX stalls.
- Prepare validated bodies on two workers so clients can process later
  replies while local transaction lookup and storage are in progress.
  The LeiosFetch wire format is unchanged.
- Trace request lifetimes and the local and network contributions to a
  closure. Acquisition ages use the intake time of the winning reply
  or forged block, before local storage work.
