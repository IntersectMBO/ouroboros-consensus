### Breaking

- `StdRunNodeArgs` gains `srnLeiosFetchConfig`. Supply `Nothing` for the
  defaults. When constructing `NodeKernelArgs` directly, set `leiosFetchConfig`
  to `defaultLeiosFetchStaticEnv` or an override. The default is now a value.
- The LeiosFetch client, peer registration and request APIs now use an
  explicit runtime. `Decision.assignRequests` replaces `leiosFetchLogicIteration`
  and `LeiosBlockTxsRequest` carries one job with its ID. Client integration
  requires network driver observations and connection-local KeepAlive RTTs.

### Non-Breaking

- Request another copy of a body or transaction job only when all of its
  sources with outstanding requests have stalled. Limit queued and sent
  requests together. Prefer closure sources with fewer recent TX stalls.
- Prepare validated bodies on two workers so clients can process later
  replies while local transaction lookup and storage are in progress.
  The LeiosFetch wire format is unchanged.
