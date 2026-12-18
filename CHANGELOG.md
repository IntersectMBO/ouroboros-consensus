# Ouroboros-consensus Changelog

The changelog is organized by the main four libraries: Core, Protocol, Diffusion
and Cardano. Each library has their own Patch, Non-Breaking and Breaking
sections.

# Changelog entries

<a id='changelog-6.0.0.0'></a>
## 6.0.0.0 -- 2026-12-18

### Breaking

- Add an idle timeout argument to `objectDiffusionOutbound` and replace its
  `MonadSTM` constraint with `MonadTimer`.

- `LeiosDbWriter.writeTxs` now takes the `LeiosPoint` of the EB.
  The tx bytes are keyed by `TxOffset`, their offset in the EB body, not by `TxHash`.
  The tx is stored if all these conditions are true: the EB body is written, the offset is in the body, the tx is not stored yet, and its size is the declared size.
  Otherwise, the tx is dropped.

- LeiosDB stores tx bytes per EB, in a new `ebTxBytes` table.
  Its key is `(ebHashBytes, txOffset)`.
  The shared `txs` table, keyed by tx hash, is gone.
  When the EB body arrives, LeiosDB allocates the rows. When the txs arrive, it fills them in place.
  Thus writes are sequential, and GC evicts an EB with range deletes.
  The `ebsMissingTxs` and `gcTxCandidates` tables, the `idx_ebTxs_txHashBytes` index and the GC sweep of orphaned txs are gone.
  There is no migration: delete existing LeiosDB files.

- Removed `deleteDanglingTxs`: `truncateLeiosDbAfterSlot` already deletes the tx bytes of the EBs it drops, and nothing else leaves tx bytes without an EB.

- `TxLimits` has the new superclass constraint `TxEbMeasureByteSize (TxEbMeasure blk)`, and `CanHardFork` has `TxEbMeasureByteSize (HardForkTxEbMeasure xs)`. The new class `TxEbMeasureByteSize` has one method, `txEbMeasureByteSize`: the size of the transaction references that an endorser-block measure counts, without the CBOR framing. `TxMeasure blk` and `IgnoringOverflow ByteSize32` return zero, and `DijkstraEbMeasure` returns its `txReferencesSize`. A block with a new endorser-block measure type must give an instance. The EB-forged machine trace reports this size as `txReferencesSize`.
- `forgeBlock` returns the new record `ForgeBlockResult`. Its field `rankingBlock` is the forged block, and its field `endorserBlock` is the `Maybe ForgedEndorserBlock` that the block announces. Only Dijkstra (`Praos2`) builds an endorser block, and only from a non-empty `fbEbTxs`. Every other era returns `Nothing`.
- `forgeShelleyBlock` returns a `ForgeBlockResult`, and requires `Foldable (WhenLeios proto)`. If the protocol has Leios and `fbEbTxs` is not empty, the header announces the endorser block that `forgeShelleyBlock` returns.
- `praos2SharedBlockForging` requires `LedgerSupportsProtocol (ShelleyBlock (Praos2 c) era)`. Its `forgeBlock` asserts that the endorser block it returns is not larger than the `llvMaxEbBodySize` of the `plvLeios` ledger view.
- `ForgeBlockArgs` has a new field, `fbEbTxs`: the transactions for the endorser block. `snapshotPartitionWithInitialPayload` selects them after the ranking-block transactions in `fbTxs`.
- `Ouroboros.Consensus.NodeKernel.Forge.forge` takes a new argument. It calls this argument with each forged endorser block after `forgeBlock` and before it adds the ranking block to the ChainDB. The node kernel passes `storeForgedEb`, and db-synthesizer passes a function that does nothing.
- `TraceForgeEvent` has a new constructor, `TraceForgedEndorserBlock`. `forge` traces it after `TraceForgedBlock` when `forgeBlock` returns an endorser block. The `tracing` library renders it under the namespace `ForgedEndorserBlock`, with the hash of the ranking block that announces the endorser block, the endorser block hash, the number of references, the size in bytes, and the selected transactions' measure (transaction bytes, execution units, and reference-script bytes).

- Ledger state snapshots are now written with snapshot encoding version 2, and
  that is the only version the snapshot decoder accepts. Snapshots written by
  earlier versions, including the pre-versioned format, cannot be read and
  have to be regenerated.
- The inner version numbers of the snapshot contents are gone: `PBftState`,
  `TPraosState`, `PolyPraosState` (for both `Praos` and `Praos2`) and the
  Shelley ledger state are no longer wrapped in `encodeVersion`, as the
  snapshot version covers all of them.
- The `WithOrigin` tip of the Byron ledger state and the last slot of
  `PolyPraosState` are now encoded with `encodeWithOrigin` (`[]` / `[x]`) like the
  rest of the snapshot, instead of the generic `Serialise` encoding.
- The result of the `DebugChainDepState` query uses the same encoding as the
  chain-dependent state in a snapshot, so it changes too: it loses the inner
  version and encodes the last slot with `encodeWithOrigin`.
- `decodeLBackwardsCompatible` was renamed to `decodeL` and only takes the
  ledger decoder. `readExtLedgerState` no longer takes a header hash decoder.

- Peras certificate forging can now return `PerasCertTooLargeError` instead of producing a certificate estimated to exceed the configured size limit.

- `snapshotPartition` was replaced by `snapshotPartitionWithInitialPayload`, which takes an additional argument.

- `BlockSupportsPeras` now requires `TxLimits blk` and `HasSizeForBlockBodyInclusion (TxMeasurePhase1 blk) (PerasCert blk)` constraints.

- Transaction selection (`getTransactionsToForge`) can now reserve room for an optional Peras certificate to be included in the same block body.

- The Dijkstra era now runs a new protocol, `Praos2` (in the new module
  `Ouroboros.Consensus.Protocol.Praos2`): Praos with the Leios overlay. Every
  Dijkstra type in `ouroboros-consensus-cardano` (`StandardDijkstraBlock`, the
  `CardanoShelleyEras` list, and the `Dijkstra` patterns of `CardanoBlock`,
  `CardanoHeader`, `CardanoGenTx`, the configurations, and so on) changes from
  `ShelleyBlock (Praos c) DijkstraEra` to `ShelleyBlock (Praos2 c)
  DijkstraEra`. `CardanoHardForkConstraints` additionally requires the new
  `LeiosCrypto c`.
- Dijkstra headers are now the Leios block header from `cardano-protocol`,
  which adds whether the block body carries a Leios certificate and an optional
  endorser block announcement. This changes the wire format of Dijkstra headers
  and blocks, and the on-disk encoding of the Dijkstra `ChainDepState`, which
  records the latest announcement. The `ChainDepState` encoding of the other
  eras is unchanged. The `LeiosEraBlockHeader` instance that adapted the Praos header to
  Dijkstra is removed, as is `ShelleyCompatible (Praos c) DijkstraEra`.
- `Praos2` validates the Leios fields of a header, failing with the new
  `LeiosEbTooBig`, `LeiosCertWithoutAnnouncement` and `LeiosCertTooYoung`
  validation errors. These constructors cannot be built for `Praos`.
- The Praos implementation moved to the new module
  `Ouroboros.Consensus.Protocol.PolyPraos`, where its types are indexed by the
  protocol so that `Praos` and `Praos2` share them:
  - `PraosState` is replaced by `PolyPraosState proto`, which gains the
    `praosStateLeiosAnnouncement` field. `PraosState c` is now a synonym for
    `PolyPraosState (Praos c)`.
  - `PraosValidationErr c` is replaced by `PolyPraosValidationErr proto c`, and
    is now a synonym for `PolyPraosValidationErr (Praos c) c`.
  - In `Ouroboros.Consensus.Protocol.Praos.Views`, `HeaderView crypto` becomes
    `PolyPraosValidateView proto crypto`, which gains the `hvLeios` field and
    signs `Signed (ShelleyProtocolHeader proto)` instead of the Praos
    `HeaderBody`. `PraosLedgerView` becomes `PolyPraosLedgerView proto`, which
    gains the Leios fields `plvCommittee`, `plvQuorumStakeThreshold`,
    `plvAnnouncementPeriodLength`, `plvVotePeriodLength`,
    `plvDiffusionPeriodLength`, `plvMaxEbBodySize` and `plvMaxEbTxsSize`.
    `forecastToPraosLedgerView` is replaced by the method
    `forecastToPolyPraosLedgerView` of the new class
    `ForecastToPolyPraosLedgerView`.
  - `Ouroboros.Consensus.Protocol.Praos` re-exports what it used to define, and
    adds the synonyms `PraosLedgerView c` and `PraosValidateView c`.
  - `PraosCrypto c` is now defined through the new `PolyPraosCrypto proto c`.
  - `praosCheckCanForge` takes the `PraosParams` instead of the whole
    `ConsensusConfig (Praos c)`.
- New data family `LeiosOnly proto a b` in
  `Ouroboros.Consensus.Protocol.Praos.Common`, which is `a` for the protocols
  without Leios and `b` for those with it. It gates the Leios fields and error
  constructors of the shared types. Its instances for `TPraos`, `Praos` and
  `Praos2` have the constructors `TPraosLacksLeios`, `PraosLacksLeios` and
  `Praos2HasLeios`.
  The synonyms `WhenLeios proto` (for `LeiosOnly proto ()`, a field only the
  protocols with Leios fill) and `VoidUnlessLeios proto` (for
  `LeiosOnly proto Void`, a constructor only they can build) name its two
  uses, and `pureLeiosOnly` is `pure` at `WhenLeios proto`.
- `ShelleyProtocolHeader` is now defined in
  `Ouroboros.Consensus.Protocol.Praos.Common`.
  `Ouroboros.Consensus.Shelley.Protocol.Abstract` still re-exports it.
- `blockMatchesHeader` for Shelley-based blocks additionally requires that the
  header's claim that the body carries a Leios certificate is true, and that a
  body does not carry both a certificate and transactions. This adds the method
  `pHeaderContainsLeiosCert` to `ProtocolHeaderSupportsEnvelope` (with
  `defaultHeaderContainsLeiosCert` for protocols without Leios) and the method
  `blockBodyContainsLeiosCert` to `ShelleyBasedEra` (with
  `defaultBlockBodyContainsLeiosCert` for eras without Leios).
- `ProtocolHeaderSupportsKES.mkHeader` takes a proxy for the era of the block
  being forged, and the Leios fields of the header as a
  `WhenLeios proto (Bool, StrictMaybe EbReferencesAnnouncement)`.
  `forgeShelleyBlock` additionally requires `Applicative (WhenLeios proto)`.
- The `EncodeDisk` and `DecodeDisk` instances for the Praos chain-dependent
  state are now for `PolyPraosState proto`, and require the new
  `SerialisePraosState proto`.
- Integrated a new `cardano-ledger`:
  - The on-disk encoding of the ledger state changes in every Shelley-based
    era.
  - `protocolInfoCardano` no longer seeds the initial stake snapshots itself
    when hard-forking at epoch 0 or 1. The ledger's `injectIntoTestState` now
    seeds them in every Shelley-based era, and seats the initial Leios committee
    in Dijkstra.
  - Dijkstra header bodies are built with the ledger's `mkHeaderBody`, which
    memoizes their serialisation. The KES signature therefore covers the bytes
    of the body as forged (encoded at the era's protocol version) or as
    received, instead of a re-encoding at the version in the header's version
    info.
  - The node-to-node CDDL for Dijkstra headers refers to the ledger's
    `dijkstra.header`, instead of aliasing the Conway header.
  - `getPoolDistr` for Shelley ledger states reads the stake pool distribution
    through the ledger's `nesStakePoolDistrG`, since `nesPd` was removed.

- `Codecs`, `Apps`, `ByteLimits` and `Handlers` in
  `Ouroboros.Consensus.Network.NodeToNode` gain fields for the LeiosNotify
  mini-protocol, which runs as a hot mini-protocol on `NodeToNodeV_16` and
  later.
- `RunNode` has the new superclass `LeiosProtocol (BlockProtocol blk)`, from
  the new module `Ouroboros.Consensus.Leios.Protocol`.
- `NodeKernel` gains `getLeiosNotifyClientStates`. `NodeKernelArgs` gains
  `maxClockSkew`, which `mkNodeKernelArgs` takes in place of a
  `SomeHeaderInFutureCheck`.
- `PolyPraosLedgerView`'s Leios fields become the one field `plvLeios`, a
  `LeiosLedgerView`, and `AnnouncedBy` gives way to `LeiosAnnouncement`.

- `TranslateProto` gains a third parameter, the ledger era being translated
  into, and `translateLedgerView` takes that era's `TranslationContext`.
- The `TranslateProto` instances from `Praos` and from `TPraos` to `Praos2`
  require the era's `TranslationContext` to be `DijkstraGenesis`. A ledger view
  forecast across the Conway-to-Dijkstra boundary now has the Leios parameters
  of the Dijkstra genesis, instead of placeholder values.

- `Codecs`, `Apps`, `ByteLimits` and `Handlers` in
  `Ouroboros.Consensus.Network.NodeToNode` gain fields for the LeiosFetch
  mini-protocol, which runs as a hot mini-protocol on `NodeToNodeV_16` and
  later.
- `Ouroboros.Consensus.Network.NodeToNode.LeiosNotify`'s `leiosNotifyProtocols`
  becomes `leiosNotifyMiniProtocol`, which does not check the version.
- `NodeKernelArgs` gains `leiosDB` and `NodeKernel` gains `getLeiosDB`.
  `mkNodeKernelArgs` takes the LeiosDB after the ChainDB, and
  `LowLevelRunNodeArgs` gains `llrnWithLeiosDB`.
- The ChainDB's `ChainDbSpecificArgs` gains `cdbsLeiosDb`, which has no
  default. `completeChainDbArgs` and `Ouroboros.Consensus.Node.openChainDB`
  take the LeiosDB after the LedgerDB's backend arguments.
- `Ouroboros.Consensus.Leios.Protocol.LeiosProtocol` gains
  `getContainsLeiosCert`, whether a header's block contains a Leios
  certificate. `defaultGetContainsLeiosCert` gives it for a protocol without
  Leios.
- The ChainDB's `openDB` and `withDB` require
  `LeiosProtocol (BlockProtocol blk)`. Before copying blocks to the
  ImmutableDB, the ChainDB pins in the LeiosDB the endorser blocks they
  certify. Its garbage collection drives the LeiosDB's.
- `Handlers`' `hLeiosFetchServer` takes the connection's LeiosDB reader.
- `Ouroboros.Consensus.Node.Tracers.Tracers` gains `leiosFetchServerTracer`,
  whose events (`TraceLeiosFetchServerEvent`, in
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace`) the `tracing` library
  renders.
- `Ouroboros.Consensus.Network.NodeToNode.Tracers` gains `tLeiosFetchTracer`,
  for the messages LeiosFetch sends and receives.
- `Ouroboros.Consensus.Network.NodeToNode.Tracers` gains `tLeiosNotifyTracer`,
  for the messages LeiosNotify sends and receives.
- `Ouroboros.Consensus.Node.Tracers.Tracers` gains `leiosDbTracer`, which the
  node's LeiosDB traces to. The `tracing` library renders its events
  (`TraceLeiosDb`).

- An endorser block may not be certified across an era boundary.
  `PolyPraosState`'s `praosStateLeiosAnnouncement` holds a
  `Strict.Either WhyNotCertifiable LeiosAnnouncement`: the announcement the next
  header may certify, or why it may certify none. `PolyPraosValidationErr`
  gains `LeiosCertAcrossEraBoundary`.
- `Ouroboros.Consensus.Protocol.Abstract` drops the degenerate
  `TranslateProto p p era` instance. `TPraos` and `Praos` each have an identity
  instance instead, and `Praos2` one that marks the pending announcement as
  made in the previous era.

- `Ouroboros.Consensus.Shelley.Ledger.Query.NonMyopicMemberRewards` was replaced
  with `QueryResultNonMyopicMemberRewards` from
  `cardano-ledger-api:Cardano.Ledger.Api.State.Query`.

- An endorser block may not be certified across an epoch boundary either.
  `WhyNotCertifiable` gains `AnnouncedInPreviousEpoch`, which
  `tickChainDepStatePolyPraos` sets when it ticks into a new epoch.
  `tickChainDepStatePolyPraos` now requires `Functor (WhenLeios proto)`.
- `PolyPraosValidationErr`'s `LeiosCertWithoutAnnouncement` carries the
  `WhyNotCertifiable` reason, the predecessor's slot and the header's slot. It
  replaces `LeiosCertAcrossEraBoundary`.
- `WhyNotCertifiable` is a `Semigroup` that keeps the more specific reason, and
  the new `markUncertifiable` uses it. Both the epoch tick and the `Praos2`
  era translation mark the pending announcement through it, so neither
  overwrites the other's more specific reason, whichever runs first.

- `NodeKernel` gains `getLeiosAnnounceState` and `getLeiosNotifyLog`.
- `announcementValidity` returns a `ValidAnnouncement`: the onset of the
  election's slot, the announcement's age and its OCIN staleness.
- `onLeiosNotifyAnnouncement` and `leiosNotifyClient` take the node's
  `AnnounceState`, `leiosNotifyServer` takes its `NotifyLog`, and
  `leiosNotifyPruner` also prunes the `AnnounceState`.

- `NodeKernel` gains `getLeiosVoteState`.
- `checkLeiosVotes` also returns the `AcceptedVote`s: each vote with its
  election slot, its committee and its `VoteWindow` (`leiosVoteWindow`).
- `leiosNotifyClient` takes the node's `VoteState`.
- The node-kernel `Tracers` gain `leiosVoteStateTracer`, of
  `TraceLeiosVoteState`s, which `newVoteState` takes.
- `appendNotifyLog` takes a `Notification` and until when it is worth
  relaying, and the log prunes each once that has passed. It does not take one
  it was pruned past already. `Notification` has `NotifyAnnouncement` and
  `NotifyVote`.
- `ExnLeiosNotifyInvalidVotes` gains `ExnLeiosInvalidVote`, with an
  `InvalidVoteReason`.
- `VoteState`'s `addVote` says what it did with a vote as an `AddVoteResult`,
  which carries no vote. `Votes` holds the `SlotVotes` of each election slot,
  and when they were last pruned. `pruneVotes` prunes them, which
  `recordVote` no longer does. `recordVote` does not keep a vote the node has
  seen, nor one whose deadline it was pruned past already.

- `lookupEbBody` returns the EB body in the bytes it arrived in, as `Maybe (Serialised EndorserBlock)`, instead of its decoded tx hashes and sizes.
  Missing bodies are `Nothing` instead of an empty list.

- `batchRetrieveTxs` takes a `Set TxOffset` and returns a `Map TxOffset ByteString` of the requested txs the point holds, without the tx hash.
  A tx counts as written once its byte in the new `ebs.txWritten` column is set, whatever its bytes.

- `lookupEbClosure` returns the EB's txs in body order, as `LeiosTx`, without their hashes.

- LeiosDB no longer tracks whether an EB is complete, and no longer tells what is written to it; the fetch logic knows that.
  `CompletedEbs`, `subscribeEbNotifications`, `LeiosEbNotification` and the `ebs.missingTxCount` column are gone.
  `scanCompleteEbClosuresNotOlderThanSlot` takes a closure as complete once each of its txs is marked written instead; the LeiosDB decodes no endorser block and checks no tx hash for it.
  Until LeiosFetch announces its acquisitions, the ChainDB learns of acquired closures only at startup.

- `Ouroboros.Consensus.Leios.Types` exports `hashLeiosTx`, the hash an endorser block names a transaction by.

- The LeiosFetch server sends the endorser block in the bytes it stores, rather than building it from its references.
  Its `BlockServed` trace gives the endorser block's size in bytes instead of its number of transactions.

- LeiosDB stores each announced point of an EB as one `ebs` row holding the whole EB: its body in the bytes it arrived in, where each tx is in the closure, and the closure, which tx writes fill in place.
  An EB announced at several points is stored at each.
  The `ebTxs` and `ebTxBytes` tables and the `ebs.status` column are gone.
  There is no migration: delete existing LeiosDB files.

- `leiosDbPromoteToImmutable` takes the slot of the ImmutableDB tip the blocks reach, and advances the promoted slot to it after copying the EBs, even if it copies none.
  At startup, the promoted slot is the one after the newest point in the immutable partition.

- `leiosDbTruncateImmutable` deletes the immutable EBs announced at or after a slot and sets the promoted slot to it, tracing `TraceLeiosDbTruncatedImmutable` when it deletes any.
  The ChainDB calls it with the ImmutableDB tip's slot when it opens, so the immutable partition does not run ahead of the ImmutableDB.
  The db-truncater deletes from both partition files with the same `deleteEbsFrom` of `Impl.SQLite.Maintenance`, opening them with `withExistingLeiosDbFile` of `Impl.SQLite.Tooling`, which replace `truncateLeiosDbAfterSlot`.
  `Impl.SQLite` no longer re-exports `vacuumLeiosDb`, which `Impl.SQLite.Tooling` exports.

- `garbageCollect` takes no slot: it deletes the rows of the volatile partition before the promoted slot before it returns, in writer jobs of a bounded number of rows each.
  The writes of a point older than the promoted slot are dropped.
  The background sweep, its `TraceLeiosDbGCError` trace and `newLeiosDBSQLiteWithGcBatchSize` are gone.

- The LeiosDB API is keyed by point: `lookupEbBody`, `lookupEbClosure` and `batchRetrieveTxs` take a `LeiosPoint`.
  They read a point older than the promoted slot from the immutable partition, any other from the volatile one, and never fall back to the other, unless a promotion overtook the read.
  `writeEbPoint` is gone: `writeEbBody` records its point, fills what it can from the bytes the LeiosDB holds, `LocalFills` naming, for each offset, the `TxLocation` of the same tx at another point, and returns the offsets of the txs the point holds, filled or written since an earlier delivery of the body, which `txWritten` tells without reading the closure.
  A fill lands only if the source's bytes hash to the tx the body lists.
  `Ouroboros.Consensus.Leios.Types` exports `TxLocation`, and `Ouroboros.Consensus.Storage.LeiosDB.API` exports `LocalFills`.
  A `TxLocation` names the source by its point, so a fill reads one row, and the `idx_ebs_ebHashBytes` index is gone.
  `writeTxs` writes only at its point: an EB announced at several points is fetched and stored at each.
  `writeTxs` takes a `Map TxOffset ByteString`, and returns the `Set TxOffset` of the txs it dropped because the EB referenced them with another size.
  `writeEbBody` returns the offsets the point holds as a `Set TxOffset`.
  `scanCompleteEbClosuresNotOlderThanSlot` returns every point whose closure is complete, not one per EB.
  `testScanEbPoints` is gone: the tests observe points through the reads the node uses.

- `leiosDbPromoteToImmutable` copies the EBs into the immutable partition before it returns, so the ImmutableDB never holds a block whose certified EB is missing there.
  It throws if an EB's closure is incomplete, which stops the node.
  It does not sync to disk: after an unclean shutdown, the ImmutableDB truncates before the first block certifying an EB the immutable partition lacks.

- `ImmutableDbArgs` gains `immCheckExternalCompleteness`, which the ImmutableDB runs on each block it validates when it opens, given the header of its `Parent`.
  A block it rejects is truncated like a corrupt one, with the new `ChunkErrIncomplete`.
  The ChainDB uses it to check that each certified EB is promoted, with the new `isImmutable` of `LeiosDbReader`.

- `TraceLeiosDbWriteJobDone` carries how long the writer spent on the job, as a `DiffTime`, rendered as `duration` in seconds like the other traces.

- Add `PerasOnly`, `WhenPeras`, and `VoidUnlessPeras` helpers for Peras-specific protocol fields and constructors.
- Add the `plvPeras` field to `PolyPraosLedgerView`. `Praos2` populates it; `Praos` has no Peras view.
- Add `PerasLedgerView` and the `PerasProtocol` class with `getPerasLedgerView`.
- Implement `PerasProtocol` for `Praos2` and the hard-fork protocol; protocols without Peras return `Nothing`.
- Require `PerasProtocol` for the block protocol in `RunNode`.

- The VolatileDB's `BlockInfo` gains `biLeios`, what the block says about Leios
  endorser blocks (`LeiosBlockInfo`), and the `VolatileDB` gains
  `getLeiosAnnouncers`. `VolatileDbArgs` gains `volLeiosBlockInfo`, which
  `completeChainDbArgs` sets.
- `extractBlockInfo` takes a function giving a block's `LeiosBlockInfo`.
- `completeChainDbArgs` requires `BlockSupportsProtocol blk` and
  `LeiosProtocol (BlockProtocol blk)`.
- `TraceAddBlockEvent` gains `ReconsideredParkedBlocks`.
- `LeiosDbHandle`'s `leiosDbGarbageCollect` is now `garbageCollect`.

- `SingleEraBlock` requires the new `BlockSupportsLeios`, whose
  `blockLeiosCert` gives the Leios certificate a block contains.
- `ShelleyBasedEra`'s `blockBodyContainsLeiosCert` is replaced by
  `blockBodyLeiosCert`, which gives the certificate itself.
- `ExtValidationError` gains `ExtValidationErrorLeiosCert`, for a block whose
  Leios certificate does not establish its claim.

- `LedgerSupportsProtocol` gains `ledgerViewAtTip`, the ledger view at the slot
  of an unticked ledger state's tip.

- `BlockSupportsProtocol` requires `LeiosProtocol` of the block's protocol, and
  `ShelleyProtocol` requires `LeiosProtocol`. `RunNode` and the ChainDB no
  longer list it separately.
- The hard fork combinator's `SingleEraBlockAndLeiosProtocol` is removed, since
  `SingleEraBlock` now implies it.

- `HeaderStateWithTime` carries the Leios part of the ledger view at its
  slot. If a `HeaderWithTime` claims that its block contains a Leios
  certificate, it carries what checking that certificate takes
  (`hwtCertRbInfo`; see the new `certRbInfo`): the new `CertRbInfo` holds
  the slot of the header's predecessor, the announcement the certificate
  certifies, and the Leios part of the ledger view at the header's slot.
- `mkHeaderWithTime` is removed. The headers of the ChainDB's selection come
  from validating their blocks: `SuccessForkerAction` receives them,
  `ValidateSuccessful` carries them, and `validateFork` requires
  `ExtLedgerState`.
- `mkHeaderStateWithTimeFromSummary` takes the ledger config and the extended
  ledger state.

- The ChainDB's `addBlockAsync`, `addBlock`, `addBlock_` and
  `addBlockWaitWrittenToDisk` take, if the block contains a Leios
  certificate, what checking it takes (a `CertRbInfo`).
- BlockFetch's matched block is now a `MatchedBlock`, which carries that
  from the header the block matched.
- `InitChainDB`'s `addBlock` is renamed `addTheFirstEbb`.

- ChainSel checks the Leios certificate of each arriving block against the
  Leios part of the ledger view at the block's slot. It records the claim that
  a valid certificate establishes, and an invalid certificate makes the block
  invalid.
- The ChainDB and `RunNode` require `BlockSupportsLeios`.

- Only the chain selection that a block's arrival triggers may set the
  tentative header, so `chainSelectionForBlock` takes a
  `TentativeHeaderPermission`.

- The VolatileDB gains `forgetLeiosCertsAtStartUpExcept`, and its trace gains
  `ForgotLeiosCertBlocks` and `ReadmittedForgottenBlock`. After initial chain
  selection, the ChainDB forgets each block containing a Leios certificate that
  is not on the selection, until the block is added again, so that ChainSel
  checks its certificate when it arrives. Forgetting stands in for deleting,
  which the VolatileDB's append-only files cannot do; see
  `docs/website/contents/explanations/valid_claims_startup.md`.

- The Leios hashes are the ledger's 32-byte hashes: `EndorserBlockHash` and
  `RankingBlockHash` replace `EbHash` and `RbHash`, and `TxHash` is now the
  ledger's transaction hash (full hash, not just body). The decoders refuse a
  hash of any other length.
- `RankingBlockHash` is a newtype whose `SignableRepresentation` is the hash's
  bytes, which votes sign. Use `toRankingBlockHash` to convert a `HeaderHash`.
- `EndorserBlock` is a newtype over the ledger's `EbReferences` and replaces
  `LeiosEb`. Build one with `mkEndorserBlock`; `endorserBlockHash` is the hash
  ranking blocks announce for it.
- Endorser blocks use the ledger's encoding and hash, a non-empty map from
  transaction hash to size. A map that names a transaction twice is refused.
- A received endorser block keeps the bytes it arrived in, so its hash is of
  those bytes.
- `deserialiseEndorserBlock` rejects an endorser block whose bytes exceed
  `maxEndorserBlockBytesSize`, which also bounds its references by
  `maxTxsPerEndorserBlock`, so it no longer counts them.
  `byteLimitsLeiosFetch` bounds a `MsgLeiosBlock` by
  `maxEndorserBlockBytesSize` plus the framing honest peers write around it.
- The endorser block functions drop their `Leios` prefix, eg
  `encodeEndorserBlock`, `endorserBlockReferences` and `referencesCapacity`.
  `leiosEbBodyItems` and `encodeLeiosEbMaxFramingSize` are gone.
- `encodeLeiosEbItemSize` is now `sizeEndorserBlockReference`.
- `leiosEbFromTxBytes` is now `endorserBlockFromTxBytes`, and `hashLeiosEb` is
  `endorserBlockHash`, which returns an `EndorserBlockHash` rather than a
  `SafeHash`.

- `ShelleyBasedEra` has a new method, `getLeiosEraDict`. It returns what the Leios protocol needs to know about the era. Only Dijkstra supports Leios, so only Dijkstra returns `Just`.
- `ShelleyBasedEra` loses the method `blockBodyLeiosCert` and `defaultBlockBodyLeiosCert`. `blockMatchesHeader` and `blockLeiosCert` read the certificate with `leiosCertBlockBodyL` from `getLeiosEraDict`.
- `serializeTxForLeios` from `Ouroboros.Consensus.Shelley.Ledger.Forge` needs `SafeToHash (Tx TopTx era)`. It uses `toCBORForBlockInclusion`, which keeps the `is_valid` flag.

- `AcceptedVote` gains `acceptedQuorum`, the weight of the votes that certify an
  announcement in its election slot.
- `recordVote` takes a `ValidatedVote`, from the new `validateVote`, and
  returns the votes' signatures when they reach quorum. `pruneVotes` traces
  the announcements whose votes missed quorum, so it runs in its own
  transaction.
- `votePruner` and `notifyLogPruner` are gone: the node prunes the notify log
  and the votes in one thread, with `pruneNotifyLog` and `pruneVotes`, every
  `leiosDeadlinePrunerInterval`, which replaces `notifyLogPruneCadence`.
- `leiosNotifyPruner` takes the node's `VoteState`.
- `ExnLeiosInvalidVote` carries the vote and its election slot rather than the
  `AcceptedVote`.
- `TraceLeiosVoteState` gains `TraceLeiosCertified`,
  `TraceLeiosAggregationFailed` and `TraceLeiosQuorumMissed`.

- `BlockSupportsLeios` gains `validateEndorserBlock`, with which a voter
  validates an endorser block on the ledger state of the announcing block,
  reading the values it needs, and looking up transactions in the tx cache
  through the given function. It calls `OnTxValidated` with the hash of each
  transaction once it validated, and goes on only if told so. It yields a
  `ValidationResult`: a `ValidationSummary` of what it reapplied and applied in
  full, however it ended, and a `ValidateEndorserBlockError` packing the block
  type's reason, unless the block is one to vote for. Block types without
  endorser blocks use `defaultValidateEndorserBlock`.
- The `BlockSupportsLeios` instance of `ShelleyBlock` moves to
  `Ouroboros.Consensus.Shelley.Leios`.
- `LeiosProtocol` gains `getLeiosKeys`, the BLS keys of a protocol's
  credentials to lead.
- `CanBeLeader` of `Praos c` and `Praos2 c` is `PolyPraosCanBeLeader`:
  Praos's credentials and, with Leios, the BLS keys.
- `ShelleyLeaderCredentials` gains `shelleyLeaderCredentialsBLSKeys`, several
  for a key rotation.
- The node-kernel `Tracers` gain `leiosVotingTracer`, of `TraceLeiosVoting`s.
  The `tracing` library logs them, each transaction the voter applies at
  `Debug`.

- Remove the `SignableRepresentation LeiosPoint` instance. Nothing signs a
  `LeiosPoint`: votes sign the announcing ranking block's `RankingBlockHash`.
- `encodeEndorserBlockSize` is the length of the bytes the endorser block was
  decoded from, rather than one computed from its references. They differ for
  an endorser block that arrived in another encoding than this node's preferred
  one.

- `TraceLeiosVoteState` gains `TraceLeiosVoteResult`, what `addVote` did with
  each vote, once per vote rather than per copy that arrives.

- `LowLevelRunNodeArgs` gains `llrnLeiosTxCacheSalt`, `NodeKernelArgs` gains
  `leiosTxCacheSalt`, and `mkNodeKernelArgs` takes an explicit cache salt.
  Custom node setups must supply an independent, securely random pair of
  `Word64`s. `stdLowLevelRunNodeArgsIO` obtains it from OS entropy;
  simulations may supply a deterministic pair.

- The LeiosDB's `writeEbBody` also takes the transactions the writer already
  holds, by offset with their bytes, and writes them in the same transaction
  as the body, as `writeTxs` would. Its promise's offsets include them.

- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type.bitmapOffsets` is renamed
  `bitmapToOffsets`.

- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs.jobCommitmentOfTxHashes`
  becomes `jobCommitmentOfTxs`: a job's commitment covers each transaction's
  size as well as its hash.

- LeiosFetch emits each endorser block and closure the node acquires on
  `LeiosAcquisitions`, a broadcast channel of the new
  `Ouroboros.Consensus.Leios.Acquisitions`. The ChainDB subscribes to it, and
  keys its acquired closures by point.
- The ChainDB's `ChainDbSpecificArgs` gains `cdbsSubscribeLeiosAcquisitions`,
  and `Ouroboros.Consensus.Node.openChainDB` takes the `LeiosAcquisitions`
  after the LeiosDB. `noLeiosAcquisitions` subscribes to a broadcast on which
  nothing is ever emitted.
- `NodeKernelArgs` gains `leiosAcquisitions`, and `mkNodeKernelArgs` takes the
  `LeiosAcquisitions` after the LeiosDB.

- The node fetches endorser blocks. Its `NodeKernel` runs LeiosFetch's
  decision loop and announcement worker, from
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel`, and gains
  `getLeiosFetchKernel`. `NodeKernelArgs` gains `leiosFetchRng`.
- `leiosNotifyPruner` gives way to `pruneLeiosNotifyToImmTip`: one
  `NodeKernel` thread prunes the LeiosNotify and LeiosFetch state
  (`pruneLeiosFetchToImmTip`) each time the immutable tip's slot advances.
- `Handlers`' `hLeiosFetchClient` and `hLeiosNotifyClient` take the peer's
  `LeiosFetchPeer`, in which the LeiosNotify client records the peer's offers.
- `Ouroboros.Consensus.Node.Tracers.Tracers` gains `leiosFetchClientTracer`.
- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client` drops
  `leiosFetchClientPeerIdle` and `LeiosFetchClientPeer`: the node runs
  `leiosFetchClientPeerPipelined` instead.
- The node's rethrow policy treats an `ExnLeiosFetchInvalidReply` as the peer
  being buggy or evil.
- `onValidAnnouncement` says whether the announcement was new, and if so
  whether it proves its election equivocated (`WhetherNewAnnouncement`,
  `WhetherEquivocationProof`).
- `onLeiosNotifyAnnouncement` and `leiosNotifyClient` take an STM action,
  which runs in the transaction that accepts a new announcement that proves no
  equivocation.

- `ChainDbArgs` gains `cdbsOnNewLeiosValidClaim`, which ChainSel calls with
  the claim of each new Leios certification it validates, and the
  announcement it certifies. `completeChainDbArgs` takes it, and
  `ignoreNewLeiosValidClaim` is for what fetches nothing. LeiosFetch fetches
  the endorser block that announcement names, rather than the one its
  election's first announcement names.
- The new `Ouroboros.Consensus.Leios.NewValidClaims.NewLeiosValidClaims` holds
  those claims until the node kernel consumes them. `openChainDB` takes its
  `recordNewLeiosValidClaim`, and `mkNodeKernelArgs` its
  `consumeNewLeiosValidClaims`, which `NodeKernelArgs` gains as
  `nextNewLeiosValidClaims`.
- `Ouroboros.Consensus.Storage.ChainDB.Impl.Leios.isLeiosValidClaim` takes
  the whole `LeiosClaim`, rather than only its ranking block hash, and
  `insertLeiosValidClaim` gives `Nothing` when it records nothing.

- `LeiosProtocol` gains `getCertifiableLeiosAnnouncement`: the announcement
  that a header containing a Leios certificate certifies, given its
  predecessor's chain-dependent state. `defaultGetCertifiableLeiosAnnouncement`
  gives it for a protocol without Leios.

- The ChainSync client's `ConfigEnv` gains `leiosMsgRollForwardCallback`, for
  each valid roll-forward, and `leiosJumpAcceptedCallback`, for each ChainSync
  jump the peer accepts. `Handlers`' `hChainSyncClient` takes the peer's
  `LeiosFetchPeer`, if the version has the Leios mini-protocols.
- A peer that rolls forward a header containing a Leios certificate, or
  accepts a jump over one, offers the endorser block it certifies. A peer whose
  headers claim two endorser blocks certified for one election is disconnected
  (`ExnLeiosTwoCertificationClaims`).

- `maxAnnouncementAgeSend` and `maxAnnouncementAgeRecv` become the accessors
  of `LeiosAnnouncementAgeLimits`, and `defaultLeiosAnnouncementAgeLimits` has
  their former values. `mkLeiosAnnouncementAgeLimits` builds other limits, and
  rejects (`InvalidLeiosAnnouncementAgeLimits`) a negative send limit or a
  receive limit that does not exceed it. `StdRunNodeArgs`'
  `srnLeiosAnnouncementAgeLimits` overrides the default in `NodeKernelArgs`'
  `leiosAnnouncementAgeLimits`. A network whose immutable tip is only minutes
  old, such as a test network, needs smaller limits.
- `newAnnounceState` and `announcementValidity` take the limits, and
  `AnnounceState` exports them as `ageLimits`.
- `leiosVoteWindow` no longer ends a vote's window at `maxAnnouncementAgeSend`,
  which it never did on mainnet.

- `withLeiosFetchPeer` passes its action the new `LeiosPeerLifetimeId` of the
  peer's registration, which keys the LeiosFetch decision loop's state. So a
  thread that outlives one registration of a peer never acts on a later one.
- `Handlers`' `hLeiosFetchClient` takes a `LeiosPeerLifetimeId`.

- `Ouroboros.Consensus.Leios.Types.LeiosEbByteSizeBounds` becomes
  `LeiosEbByteSizes SizeLimit`. `LeiosEbByteSizes` holds an endorser block's
  body size (`lebBodySize`) and the total size of the transactions it
  references (`lebTxsSize`, now a `Word64`), and its `SizeRole` index says
  whether these are the ledger's limits or a block's actual sizes.
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision` no longer re-exports
  it.
- `ValidAnnouncement` gains `announcementEbBounds`, the ledger's bounds on
  the endorser block as of the announcement's slot. `validateAnnouncementHeader`
  also returns them.

- `storeForgedEb` is removed. The node kernel relays the announcement of each
  endorser block it forges, and queues the endorser block, with the header
  announcing it, for a worker thread that hands them to LeiosFetch
  (`onForgedLeiosEb`), so the forge waits on neither LeiosFetch nor the
  LeiosDB. LeiosFetch takes the endorser block in as it would from a peer: it
  takes it into the LeiosTxCache and writes it with its transactions, in one
  write, and once the write lands, records its transactions in the
  LeiosTxCache as validated, holds it with no job left and emits `AcquiredEb`
  and `AcquiredEbTxs`, so the node offers it.
- `ForgedEndorserBlock` carries the major protocol version its transactions
  were validated under (`forgedEbTxsProtVer`), which `forgeLeiosEb` takes.
- The function `forge` calls with a forged endorser block also takes the
  Leios part of the ledger view at the block's slot.

- LeiosFetch sends an endorser block in `MsgLeiosBlock` as its bytes CBOR-in-CBOR (`#6.24(bytes .cbor eb_references)`), so a server sends the bytes the LeiosDB holds without decoding them.
  The bytes carry no version: whoever decodes them knows the era from the announcement.

- The node's LeiosFetch protocol is `LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx`, and `codecLeiosFetch` is a plain `Codec`.
  `Codecs`' `cLeiosFetchCodec`, `Tracers`' `tLeiosFetchTracer`, `Handlers`, `leiosFetchClient` and `leiosFetchServer` change type with it.

- `deserialiseEndorserBlock` takes a proxy of the era and a `Serialised EndorserBlock`, and decodes the bytes at the era's ledger version.
  `serialiseEndorserBlock` returns a `Serialised EndorserBlock`.

- Bumped `cardano-ledger` to master, with the endorser block and Leios certificate rules.

- A Shelley-based `GenTx` holds the ledger's `MempoolTx`, and its codec uses the mempool transaction format.
  In Dijkstra that format omits the `is_valid` flag, so tx-submission no longer sends it.
  `mkShelleyTx` and `applyShelleyBasedTx` take a `MempoolTx`.

- The LedgerDB applies a block containing a Leios certificate after the endorser block it certifies, when validating, replaying and in `reapplyThenPushNOW`.
  The endorser block applies on the state its predecessor left, without validating its transactions, and its differences come first.
  `LedgerDB.openDB`, `V2.mkInitDb`, `ValidateArgs` and `V2.reapplyThenPush` take a `ResolveEndorserBlock`, which the ChainDB reads from the LeiosDB.

- `BlockSupportsLeios` gains `ledgerAnnouncedLeiosPoint`, the endorser block the ledger records its tip announced, and `applyEndorserBlock`, which decodes and applies that endorser block, reading the values it needs through the given function.
  Block types without endorser blocks use `defaultLedgerAnnouncedLeiosPoint` and `defaultApplyEndorserBlock`.
  It fails with an `ApplyEndorserBlockError`: the endorser block does not decode, or the block type has none. The LedgerDB throws it as `ExnCannotApplyEndorserBlock`.
  Dijkstra applies with the ledger's `applyEndorserBlockNoValidation`, and the hard fork combinator dispatches on the era of the state.
  The `HardForkBlock` instance moved to `Ouroboros.Consensus.HardFork.Combinator.Ledger` and needs `HasCanonicalTxIn` and `HasHardForkTxOut`.

- `LeiosEraDict` requires `DijkstraApplyBlock` and a decoder of the era's transactions.

- `ChainDbFailure` gains `ChainDbMissingEndorserBlock`.
  Like a missing block, it shuts the node down and triggers full validation on the next start.

- `LedgerSupportsMempool` has two new methods. `txLeiosMemoizedHashAndBytes`
  gives a transaction's memoized hash and its bytes as Leios sends and stores
  them. An endorser block references the transaction by that hash
  (`hashLeiosTx`) and the bytes' length. A block
  type without endorser blocks uses `nothingTxLeiosMemoizedHashAndBytes`.
  `tickedLedgerMajorProtocolVersionWord16` is
  the major protocol version, as a `VersionWord16`, under which a ticked
  ledger state validates transactions. A block type whose ledger never
  changes its protocol version gives that version to
  `fixedTickedLedgerMajorProtocolVersionWord16`.
- The `Mempool` has `getLeiosTxIndex`: the `ByteArray`s of its
  transactions that an endorser block can reference, by the hash it
  references them by, and the major protocol version they were all validated
  under, as a `LeiosMempoolTxs` from `Ouroboros.Consensus.Leios.Types`.
  Callers restrict it to the requested hashes before converting the arrays to
  `ByteString`s outside STM.

- `ForgeBlockArgs` gains `fbLeiosCert`, the certificate of the endorser block
  the block's predecessor announced, if the block certifies it.
- `forge` takes a function `RealPoint blk -> LeiosAnnouncement -> m (Maybe LeiosCert)`,
  before the endorser block callback. It gives the certificate for the
  announcement of the block at that point. `forge` calls it only when
  `leiosAnnouncementToCertify` gives its predecessor's announcement, and the
  block certifies when it gives a certificate.
  Such a block carries no transactions and announces no endorser block.
- `TraceForgeEvent` gains `TraceForgedCertifyingBlock`,
  `TraceNotCertifiable` and `TraceNoLeiosCert`.
- `ShelleyCompatible` gains `protocolLeiosEraDict`, the era's `LeiosEraDict`
  when the protocol has Leios. Only an era with a `LeiosEraDict` can have an
  instance with a protocol that has Leios.

- `LeiosProtocol` gains `leiosAnnouncementToCertify`: the announcement that a
  header at a given slot may certify, or why it may certify none, given its
  predecessor's chain-dependent state ticked to that slot. Header validation
  rejects a header that contains a Leios certificate exactly when it gives
  `Left`. `defaultLeiosAnnouncementToCertify` gives it for a protocol without
  Leios.

- `LeiosDbWriter.writeTxs` returns `Promise m ()`: it no longer reports the
  txs it dropped because the EB declares another size for them. It still drops
  them.

- The Dijkstra header hash covers only the original header body bytes and the
  raw KES signature, so the encoding of the enclosing array does not affect it.

- `CurrentSlot` also carries the wall-clock onset of the current slot, which
  `knownSlotWatcher` also passes to its action.

- The LeiosFetch `MsgLeiosBlockTxsRequest` wire format changes: each bitmap
  chunk is now an 8-byte CBOR byte string (the CIP-164 MSB-first bitfield
  representation) instead of a 64-bit unsigned integer, and the bitmap's
  total width is `maxTxsPerEndorserBlock` (the node's design ceiling on an
  endorser block's tx count) rounded up to a multiple of 64 (currently 17142
  rounded up to 17152, 268 chunks), so every chunk, including the last, stays
  a fixed 8 bytes. The decoder now rejects an empty request, a chunk index at
  or beyond that bound, a chunk of the wrong byte length, and an empty
  `MsgLeiosBlockTxs` reply. Old and new peers cannot interoperate on
  `MsgLeiosBlockTxsRequest`.
- In `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type`, `TxBitmaps` is
  renamed to `TxsBitmap` and is now the new
  `Ouroboros.Consensus.Util.SparseBitmap.SparseBitmap`; `bitmapToOffsets` and
  `offsetsToBitmap` give way to `txsBitmapToTxIndices` and
  `txsBitmapFromTxIndices maxTxs`, the latter now taking the bitmap's total
  width as an explicit `Int` argument; the module also exposes
  `txsBitmapChunkWidth`, `encodeTxsBitmap` and `decodeTxsBitmap maxTxs`.

- Monomorphize types to `ExtLedgerState`:
  - `Forker`, `ForkerEnv`, `SuccessForkerAction`
  - `ValidateArgs`
  - `LedgerDB`, `LedgerDBEnv`, `LedgerDBHandle`, `LedgerDBState`. `LedgerDbCfgF`
  - `LedgerSeq`
  - `TestInternals`
  - `StateRef`, `LedgerTablesHandle`
  - `LSMConstraints`
  - `StreamingBackend`, `YieldArgs`, `SinkArgs`, `Yield` and `Sink`
- Deleted `LedgerDB'`, `TestInternals'`, `Forker'` and `LedgerSeq'`.
- Remove `All Top (HardForkIndices blk)` from
  `Ouroboros.Consensus.Peras.Context.embedBoundedEpochContext` which cascades as
  a now redundant constraint all over the codebase.

- A block forged without preparation (see prepared forging below) certifies
  and announces nothing.
- `forge` takes the proof that the node leads the slot, from
  `firstLeadingSlot`, and the block prepared for the slot, if any. It no longer
  checks leadership, and no longer traces `TraceStartLeadershipCheck` or
  `TraceNodeIsLeader`. The certificate callback moved to `prepareBlock`.
- `TraceForgeEvent` drops `TraceBlockContext`, `TraceLedgerView` and
  `TraceNoLedgerView`, which the forge no longer traces, and with them their
  namespaces `BlockContext`, `LedgerView` and `NoLedgerView`. A slot beyond
  the ledger view forecast is skipped without a trace.
- `NodeKernelArgs` has a new field, `preparedForgingLeadSlots`, and
  `RunNodeArgs` one, `rnPreparedForgingLeadSlots`, of the new
  `PreparationLeadSlots`: none or one, which suffices up to medium endorser
  block sizes. With none, the node forges every block without preparation, so
  its blocks certify and announce no endorser blocks.
- `prepareBlock` takes the `SystemTime`, to get the mempool's snapshot within
  the time until the block's slot.
- `TraceForgeEvent` has new constructors: `TraceStartPreparing`,
  `TracePreparedTxs`, `TraceStartForgePrepared`, `TraceStartForgeUnprepared`,
  `TraceCertifying` and `TraceEndorserBlockCutShort`.

- The node-to-client ChainSync server sends each CertRB with its endorser block's transactions in the body. Other blocks are sent as stored.
  - `chainSyncBlockServerFollower` gives each block with its header: `WithPoint blk (Header blk, Serialised blk)`.
  - `chainSyncBlocksServer` also takes the block config, the codec config and a `LookupEndorserBlock m`. It needs `BlockSupportsProtocol`, `BlockSupportsLeios`, `DecodeDisk` and `EncodeDisk` instead of `HasHeader (Header blk)`.
  - `hChainSyncServer` also takes a `LookupEndorserBlock m`, and uses the follower above. `mkApps` builds the lookup from a LeiosDB reader per connection.
  - `mkHandlers` needs `BlockSupportsLeios` and `SerialiseDiskConstraints`.
  - `chainSyncServerForFollower` takes a function that prepares each block before it is sent, given the point before it. Pass `\_ -> pure` to send blocks as they are.

- `mkNodeKernelArgs` takes the node's `TxSubmissionLogicVersion`, for which it
  builds the default `MiniProtocolParameters` with `ouroboros-network`'s
  `mkDefaultMiniProtocolParameters`.
- `NodeKernel` has a new field, `getTxSubmissionConfig`, which gives a
  connection's `TxSubmissionConfig` for its negotiated `NodeToNodeVersion`.
- `NodeKernel` now builds `getTxDecisionPolicy` from the node's
  `MiniProtocolParameters` with `mkNodeTxDecisionPolicy`. The node halts if the
  tx-submission configuration is invalid.
- `Ouroboros.Consensus.Network.NodeToNode.mkHandlers` and
  `Ouroboros.Consensus.Node.mkNodeToNodeApps` no longer take a
  `TxSubmissionLogicVersion`: the inbound tx-submission logic is the
  `txSubmissionLogicVersion` of the `NodeKernelArgs`' `MiniProtocolParameters`.

- `getSnapshotFor` is now time-capped: building the snapshot reapplies the
  mempool's transactions against the given ledger state in steps under a time
  limit (a tenth of `mempoolTimeoutCapacity`, floored at 0.1s — also the
  default when no `MempoolTimeoutConfig` is given), and when the time limit
  runs out the snapshot contains only a prefix of the mempool's transactions.
  Each step resolves only the inputs declared by its own transactions, so a
  snapshot that is cut short never pays for LedgerDB reads of transactions it
  did not reach.
- `TraceEventMempool` has a new constructor `TraceGetSnapshotFor`, emitted
  after every snapshot computation. It carries the time limit, the slot the
  snapshot is for, the hash of the ledger state it is taken at, how long it
  took, the number of reapplication steps performed and whether reapplication
  processed every transaction or hit the time limit. Without the latter, a
  block forged from a time-capped snapshot is indistinguishable from a block
  forged from a small mempool.
- `Ouroboros.Consensus.Mempool.Impl.Common`: `revalidateTxsFor` and
  `revalidateTxsFor'` now take a function to read ledger tables
  (`LedgerTables blk KeysMK -> m (LedgerTables blk ValuesMK)`) instead of a
  `ReadOnlyForker`, so the same revalidation primitive serves both the
  background sync (reading through a forker) and the snapshot path (reading
  through the LedgerDB or the mempool's cached values).
- `Ouroboros.Consensus.Mempool.Impl.Common`: removed `computeSnapshot` and
  `snapshotFromValidTxs`; snapshots are built with `snapshotFromIS`, or with
  the new `snapshotFromTxSeq`, which takes the set of transaction ids as an
  argument (see `isTxIds`) so `snapshotHasTx` stays `O(log n)` without
  rebuilding the set on every snapshot.

- The major protocol version that `forgeLeiosEb` takes and
  `forgedEbTxsProtVer` holds is a `VersionWord16` instead of a `Version`.

- `HasTxs` and its `extractTxs` move out of the library, as only tests and
  tools use them. `unstable-consensus-testlib`'s `Test.Util.BlockTxs` has them
  as `HasBlockTxs`, with `extractTxs` returning the block's `GenBlockTx`s and
  `blockTxToMempoolTx` converting one to a fresh submission. The Byron and
  Shelley instances live in their testlibs, and so does `countByronGenTxs`.
- The Dijkstra conversion resets the phase-2 validity claim, as decoding a
  fresh submission does; extraction keeps the transaction and its flag.

- `LeiosTxCache`'s `insertBody` returns the insert summary and the locations
  of the body's txs by offset, replacing `insertBodyAndFoldl'`;
  `evictOlderThan` returns the evicted points, replacing
  `evictOlderThanFoldl'`.
- `insertBody` takes the `EndorserBlock`, and `LeiosTxCache` loses its body
  type parameter. `ReferencesTxsByHash`, `PackedEndorserBlock` and
  `packEndorserBlock` are removed.

- db-analyser's ledger analyses apply the endorser block a block certifies
  before the block, instead of failing on it. `FromLedgerState` carries the
  `ResolveEndorserBlock` to do so.
- `benchmarkLedgerOps` reports `endorserBlockTime` and `mut_endorserBlock`,
  the cost of resolving and applying that endorser block. Its tables read
  counts towards `tableReadTime`.

- `IOLike` gains `checkIfIO :: proxy m -> Maybe (IO :~: m)`, an equality
  witness for selecting IO implementations. The IO instance returns
  `Just Refl`; instances for other monads must return `Nothing`.

- `applyEndorserBlock` also returns the `TxsTotals` of the endorser block's transactions: their count, bytes and execution units.
  `applyEndorserBlockIfCertified` returns them beside the endorser block's differences.

- `BlockSupportsLeios` gains `blockTxsTotals`, the `TxsTotals` of a block's own transactions, `mempty` by default.
  Shelley-based blocks total theirs from Conway on.

- `TraceValidateEvent` gains `AppliedBlockTotals`, traced with the totals of the transactions applied through each block.
  It renders as `ChainDB.AddBlockEvent.AddBlockValidation.AppliedBlockTotals` at `Info`, with the counters `cumulativeTxs`, `cumulativeTxBytes`, `cumulativeTxExUnitsMem` and `cumulativeTxExUnitsSteps`.
  The initial chain selection emits no metrics for it.

- `TraceDownloadedHeader` and `AddedBlockToVolatileDB` carry the block's
  `LeiosBlockInfo`, and `AddedToCurrentChain` and `SwitchedToAFork` carry the
  `LeiosBlockInfo` of each adopted block that announces an endorser block or
  contains a certificate. Their traces show the endorser block a block
  announces and whether it contains a certificate.

- `TraceForgedBlock` has the hash of the endorser block that the forged block
  certifies, if any, and replaces `TraceForgedCertifyingBlock`.
- `TraceForgedBlock` no longer has the mempool size, which nothing read, and
  neither has `TransactionsToForge` `forgingMempoolSize` any more. It renders
  the measure of the block's transactions, as `TraceForgedEndorserBlock` does.

- `getSnapshotFor` takes the capacities of a ranking block and an endorser
  block to fill, and a time limit, instead of deriving the time limit from the
  mempool's `MempoolTimeoutConfig`. It stops re-applying the mempool's
  transactions once they fill both or the time runs out.
- `getSnapshotFor` returns `TransactionsToForge`: the transactions of the
  ranking block and of the endorser block, with each part's measure, and
  whether the time limit cut re-applying them short. It partitions them before
  returning.
- `TraceForgedBlock` carries the block's `TxMeasure` and
  `TraceForgedEndorserBlock` the endorser block's `TxEbMeasure`, instead of a
  `MempoolMeasure` each.

- LeiosFetch rejects an endorser block body when a referenced transaction
  definitely fails its slot's `maxTxSize` check, allowing one percent above the
  ledger size limit.
- Carry the forecast limit through
  `LeiosLedgerView` and `LeiosEbByteSizes`, and pass it through `TranslateProto`
  from the source ledger forecast when crossing into the first Leios era.

- A prepared block certifies an endorser block only if the node holds its
  closure and the closure applies. Otherwise the node forges an ordinary block,
  not a certifying block it could not select, and traces the new
  `TraceNoEndorserBlock` or `TraceEndorserBlockNotApplicable`, with
  the endorser block's point.

- Build against `ouroboros-network` 3.0.0.0, `network-mux` 2.0.0.0 and
  `cardano-diffusion` 2.0.0.0.
- `NodeKernelArgs` gains `txTierRng`, which seeds the inbound tx-submission
  registry. The registry polls local roots for txids at full speed.
- `Ouroboros.Consensus.Network.NodeToNode.mkApps` requires `Hashable addrNTN`.

- `LocalTxMonitor` serves the mempool's transactions as the new data family `LocalTxMonitorTx`, instead of `GenTx`.
  For Byron it wraps `GenTx`; for Shelley through Conway it wraps ledger's `MempoolTx`, with the same bytes as before.
  From Dijkstra on it wraps ledger's `Tx TopTx`, which keeps the `is_valid` flag, so a client can tell the phase-2 invalid transactions the mempool admits from the valid ones.
  `LocalTxSubmission` and the other mini protocols do not change.
  `localTxMonitorServer`, `Handlers`, `Codecs'`, `identityCodecs` and `Tracers'` are typed with `LocalTxMonitorTx`.

- `LedgerSupportsMempool` gains `validatedTxToLocalTxMonitorTx` beside `txForgetValidated`, and requires `Show (LocalTxMonitorTx blk)`.
  Each instance defines the new conversion explicitly, with no default.
  `RunNode` also requires `ShowProxy (LocalTxMonitorTx blk)`, and `SerialiseNodeToClientConstraints` requires `SerialiseNodeToClient blk (LocalTxMonitorTx blk)`.

- `ShelleyBasedEra` gains the associated type `EraLocalTxMonitorTx` (`MempoolTx` through Conway, `Tx TopTx` for Dijkstra) and `validatedTxToEraLocalTxMonitorTx`.
  Every era defines both explicitly, with no defaults. The payload must support `Eq`, `Show`, `Typeable`, and CBOR encoding and decoding.

- `TraceStartLeadershipCheck` carries the current slot beside the slot for
  which we check leadership, and its trace shows it as `currentSlot`.
  `firstLeadingSlot` takes the current slot for it.

- Leios votes are signed and verified without a signing context, as cardano-base master's BLS interface was simplified to be less parameterized, to avoid relying on callers to supply correct parameters: it fixes each _domain separation tag_ internally, so there is no way to pass the wrong one.
- Peras's committee `createProofOfPossession` and `verifyProofOfPossession` use cardano-base's proof of possession and no longer take the stake pool's `KeyHash`.
- The Leios committee and Peras take the ledger's proven Leios verification keys (`LeiosVerificationKey ProvenPossession`) from the stake distribution.

- `LeiosNotifyPeerState` groups `lnpsVotes` by slot in `LeiosNotifySlotVotes`
  buckets and gains `lnpsVotesPrunedAt`. `leiosDeadlinePruner` takes the
  registered LeiosNotify client states. `pruneLeiosNotifyToImmTip` now returns
  `m ()` instead of `STM m ()`.
- `LeiosNotifySlotVotes.lnsvSeats` uses `LeiosSeatSet`, an abstract newtype over
  `IntSet` representing `Set LeiosSeatId`. Construct it with `emptyLeiosSeatSet`
  and `insertLeiosSeat`; the constructor is private so indices remain in the
  `Word16` range.

- `RunNodeArgs`' `rnTxSubmissionLogicVersion` is replaced by
  `rnTxSubmissionLogic`, of `cardano-config`'s type `TxSubmissionLogic`
  (re-exported from `Ouroboros.Consensus.Node`): `TxSubmissionLogicV1`, or
  `TxSubmissionLogicV2` with the node's `NodeTxSubmissionConfig`, its
  tx-submission window and request size. Only the V2 logic reads those, so
  only V2 carries them. `mkNodeKernelArgs` takes the `TxSubmissionLogic` in
  place of the `TxSubmissionLogicVersion`, and builds the default
  `MiniProtocolParameters` from it, in place of
  `defaultNodeTxSubmissionConfig`.
- The `diffusion` library depends on `cardano-config`, now `^>=4.0`, which
  reads format version 4 of the node configuration.

### Non-Breaking

- Support the Object Diffusion `MsgServerIdle` message. Return agency after a
  bounded wait so the client can terminate gracefully.
- Add `byteLimitsPerasCertDiffusion` and `byteLimitsPerasVoteDiffusion`,
  using the shared network size budgets and the same batch bounds as the Object
  Diffusion clients.

- Added `Ouroboros.Consensus.Leios.Types.TxOffset`.

- `Ouroboros.Consensus.NodeKernel.Forge.forge` gives `ebCapacityTxMeasure` to `snapshotPartitionWithInitialPayload`. If the mempool has more transactions than the Dijkstra ranking block takes, the node forges an endorser block with the next transactions.
- New in `Ouroboros.Consensus.Leios.Types`: the record `ForgedEndorserBlock` holds an endorser block and the bytes of its transactions. `forgeLeiosEb` builds a `ForgedEndorserBlock` from the bytes of the transactions.

- Added `HasSizeForBlockBodyInclusion` type class to measure arbitrary objects to be included as part of a block body.

- Added `PerasCertSize` type alias, with a Dijkstra default of 40,000 bytes.

- Added `perasCertSizeUpperBound` to compute a tight size upper bound for `V1.PerasCert` without serialising them.

- Added `splitAfterTxSizeWithInitSize` and `splitAfterTxSizeWithInitSizeOn`, which supersede `splitAfterTxSize` and `splitAfterTxSizeOn`, respectively.

- New `praos2SharedBlockForging` in `Ouroboros.Consensus.Shelley.Node.Praos`,
  used to forge Dijkstra blocks. Forging does not yet certify or announce
  endorser blocks.
- New `TranslateProto` instances from `Praos` and from `TPraos` to `Praos2`.
- New `minCertificationSlot` in `Ouroboros.Consensus.Leios.Types`: the earliest
  slot at which a block may certify an endorser block announced in a given slot,
  once the announcement, vote and diffusion periods have elapsed.
- New `TypeSwitch` class in `Ouroboros.Consensus.Protocol.Praos.Common`, used to
  build the `LeiosOnly` values that only one kind of protocol can have.

- New LeiosNotify mini-protocol, in
  `Ouroboros.Consensus.MiniProtocol.LeiosNotify.*`, numbered as the
  cardano-blueprint numbers it.
- The node's LeiosNotify client validates each announcement, offer and vote,
  and disconnects a peer that sends one an honest peer would not.
- `Ouroboros.Consensus.Util.CBOR` gains `decodeListUpTo` and `decodeMapUpTo`.
- Requires `typed-protocols` 1.2.2.

- LeiosDB SQLite backend: include endorser block components with status 3 (marked for GC) into the predicate that detects if there's GC work to be done.

- `ModChainSel p t` is a `LeiosProtocol` when `p` is.
- The in-memory LeiosDB pins and garbage-collects endorser blocks, rather than
  ignoring both. It does so at once, where the SQLite one copies and sweeps in
  the background. Promoting an endorser block whose closure is incomplete fails.
- New LeiosFetch mini-protocol, in
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.*`, numbered as the
  cardano-blueprint numbers it. The node's client requests nothing yet. Its
  server serves endorser blocks and their transactions from the LeiosDB, and
  disconnects a client that requests one it does not hold.
- `Ouroboros.Consensus.Leios.Types` gains `LeiosTx`, `decodeLeiosEb`,
  `maxLeiosEbBytesSize` and `maxTxsPerEb`.
- The node opens a LeiosDB: `leios.vol.db` beside the VolatileDB, and
  `leios.imm.db` beside the ImmutableDB.
- The in-memory LeiosDB's `writeEbBody` throws for a point not yet written,
  as the SQLite one's does.

- Define a new `CardanoNodeToClientVersion20` and `ShelleyNodeToClientVersion16`.
- New `GetStakePoolState` query, with tag 40, for more information see
  [`cardano-ledger`'s issue](https://github.com/IntersectMBO/cardano-ledger/issues/6147).

- The node relays the announcements its LeiosNotify clients accept: at most two
  per election, and only until the election's slot is
  `maxAnnouncementAgeSend` old.
- New `Ouroboros.Consensus.Leios.AnnounceState`, the announcements the node has
  accepted from any peer.
- New `Ouroboros.Consensus.Leios.NotifyLog`, the one log of notifications that
  every LeiosNotify server reads from.

- The node relays the votes its LeiosNotify clients accept: the first valid
  vote of each seat in an election, only for an announcement the node relayed,
  and only from when the vote's window opens until its diffusion period ends
  or that announcement expires.
- The node disconnects a peer that sends an invalid vote, unless the node drops
  the vote unverified: it is late, for an announcement the node does not relay,
  or of a seat the node already has a vote of.
- The node's client accepts a vote until `voteLateGrace` after its diffusion
  period ends, rather than after its voting period ends.
- New `Ouroboros.Consensus.Leios.VoteState`, the votes the node has accepted
  from any peer, for every election whose votes are still worth relaying.
- The node's client waits for the window of a vote that arrives early, within
  the clock skew, before it adds it.
- A vote's deadline is the end of its diffusion period, when the earliest block
  that can carry its certificate is due. The node keeps and relays a vote
  only if it has it by then, and traces any other as arrived too late. It
  relays none later than `leiosDeadlinePrunerInterval` after its deadline.
- `AnnounceState` tells whether the node accepted an announcement
  (`hasAnnouncement`).
- `...Client.Announcements.Validation` exports `announcingRbHash`.
- Pruning the `NotifyLog` costs time in proportion to what expires, not to the
  size of the log.

- New `GetLeiosCommittee` query, with tag 41, answered by the ledger's
  `queryLeiosCommittee` (see [cardano-ledger#6146](https://github.com/IntersectMBO/cardano-ledger/issues/6146)).

- Add `LogFormatting` instances for `VoidPerasError blk`, `V1.PerasError blk`, and `PerasConversionError`.
- Add `LogFormatting` instances for `WFAError` and `VotingCommitteeError crypto` with both `WFALS` and `EveryoneVotes`.

- Add `LogFormatting` instance for `PolyPraosValidationErr Praos` and `PolyPraosValidationErr Praos2`.

- ChainSel parks a block containing a Leios certificate until the LeiosDB holds
  the closure of the endorser block it certifies, and reconsiders it once the
  LeiosDB reports that closure complete.

- The new `Ouroboros.Consensus.Leios.Cert` gives the claim a block's Leios
  certificate makes (`leiosClaim`) and verifies the certificate against the
  committee in the ledger view at the block's slot (`verifyLeiosClaim`).
- `Ouroboros.Consensus.Storage.ChainDB.Impl.Leios` gains `LeiosValidClaims`,
  the claims some valid certificate has established.

- `Ouroboros.Consensus.Ledger.SupportsProtocol` gains `leiosLedgerViewAtTip`.

- The node kernel writes each forged endorser block to the LeiosDB. The forge does not await the writes. On SQLite, it blocks while the write queue is full, and if a write fails, the node stops.
- The depth of the LeiosDB SQLite write queue counts three jobs for the forge: the point, the body and the transactions of a forged endorser block.
- `Ouroboros.Consensus.Storage.LeiosDB.API` exports `storeForgedEb`, which writes a forged endorser block to the LeiosDB. The node kernel gives it to `forge`.

- The node aggregates the votes for an announcement into its certificate once
  they reach quorum, before `pruneVotes` passes their deadline, and keeps the
  certificate until the announcing block is immutable (`recordCertificate`,
  `getCertificate`, `pruneCertificates`). It traces an announcement whose votes
  missed quorum when `pruneVotes` passes their deadline.

- The node votes for the endorser block the tip of its selection announces,
  once it acquired all of it, with each BLS key of its block forging that
  holds a seat in the election: if it accepted the announcement within L_hdr
  and no other of the election, and its transactions apply to the announcing
  block's ledger state. It votes once the window to vote opens.
- The node validates one endorser block at a time, as soon as it is complete, and
  stops once the tip announces another block or the window closes. The
  transactions it validated go into the LeiosTxCache once it stops, so
  validating again only reapplies them.
- The node never votes for competing blocks: the slot of its current vote
  round never decreases, and it votes at most once per election.
- The node votes only for an endorser block whose transactions fit
  `ebCapacityTxMeasure`, as when forging.
- `AnnounceState` tells whether the node accepted another announcement of the
  election of an announcing block (`isEquivocated`), and how long after its
  election slot began it accepted the block's (`acceptedAnnouncementAge`).

- `Ouroboros.Consensus.Tracing.LeiosNotify` formats the LeiosNotify messages a
  node sends and receives, with the fields of the Leios prototype's logs.
  `HasLeiosAnnouncement` reads the endorser block a header announces without a
  block config.

- `TraceLeiosVoteState` is formatted too.

- New `Ouroboros.Consensus.Leios.TxCache`, the LeiosTxCache: an in-memory
  index of the transactions the node holds that the endorser block bodies it
  most recently took in reference. It records whether each is validated, and
  where a LeiosDB write of it landed.
  `Ouroboros.Consensus.Leios.TxCache.API` is its interface, and
  `Ouroboros.Consensus.Leios.TxCache.Reference` is its pure reference
  implementation, which `newPureLeiosTxCache` wraps.

- `Ouroboros.Consensus.Leios.TxCache` gains `newHashTableLeiosTxCache`, a
  LeiosTxCache backed by a mutable, salted, open-addressing hash table, in
  `Ouroboros.Consensus.Leios.TxCache.Optimized`.
  Hash-table failures raise `ExnMutableHashTable` and shut down the node
  rather than disconnecting only the peer.
  Production obtains the cache's 128-bit salt directly from OS entropy,
  independently of the protocol PRNGs; simulations supply a deterministic salt.
  The constructor selects its IO specialization even through polymorphic
  callers, using the new `IOLike.checkIfIO` equality witness. The optimized
  module also exports
  `newHashTableLeiosTxCacheSlowForBenchmark` for measuring the generic IO path.
  The hash table's `alter` updates a key in one probe, returning its old value.
  Startup rejects point limits that do not fit their packed IDs and a
  production table too small for the design's worst-case population, using
  `ExnLeiosTxCacheConfig` as a node-fatal configuration failure.

- New `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision`, which decides
  for all peers at once what to request of the endorser blocks the node is
  acquiring, from the peers' offers and within a byte budget per peer.
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs` divides a closure into
  the jobs it requests.
- `Ouroboros.Consensus.Leios.Types` gains `LeiosEbByteSizeBounds`, the ledger's
  bounds on the byte sizes of an endorser block.
- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type` gains `offsetsToBitmap`,
  the inverse of `bitmapToOffsets`.

- New pipelined LeiosFetch client (`leiosFetchClientPeerPipelined`), with
  `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies`: it sends the
  requests assigned to its peer, checks and writes the replies, and emits
  each acquisition once its write is durable. A peer that replies as an honest
  one would not is disconnected by an `ExnLeiosFetchInvalidReply`, including
  one that serves a transaction of another size than its endorser block
  declares.
- The client writes a body together with the transactions it references that
  the node's mempool holds (`lfcMempoolTxs`), so it fetches none of them, and
  traces where each body's transactions come from, along with the
  LeiosTxCache's summary of taking the body in
  (`TraceLeiosFetchClientBlockTxSources`).
- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace` gains
  `TraceLeiosFetchClientEvent`, `FetchArrivalBytes` and
  `LeiosTxCacheInsertBodySummary`, which
  `Ouroboros.Consensus.Leios.TxCache.API` re-exports.

- The node's LeiosNotify servers offer each endorser block and closure that
  LeiosFetch acquires at a point, at that point, while the NotifyLog still
  holds an announcement there (`leiosOfferRelay`).

- The node accepts the announcement that a header carries once its ChainSync
  client has validated the header, as it would one from a LeiosNotify peer: it
  relays a new and fresh one, and focuses the election of a new one.

- `Ouroboros.Consensus.Leios.Types` gains `leiosEbByteSizes`, an endorser
  block's actual sizes, and `idLeiosEbByteSizesLimit`, which fixes the index
  of a `LeiosEbByteSizes` of limits where nothing else does.
- `Ouroboros.Consensus.Leios.Protocol` gains `leiosEbByteSizeBounds`.

- The Dijkstra endorser-block capacity is zero while the epoch's committee
  cannot reach a quorum, that is while its seats with a voting key hold less
  stake than the quorum threshold. The mempool then makes no room for endorser
  blocks, and producers announce none.

- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision` gains
  `holdForgedEb`: once the write of an endorser block the node's own forge
  produced lands, it holds that block with no job left, whatever its point was
  in, and returns the acquisitions not yet emitted at that point.
- `Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation`
  gains `validHeaderAnnouncement`: the announcement a header carries, once the
  header is known to be valid, as one the node's own forge built is.

- Added `hashSerialisedEndorserBlock`, which hashes an endorser block's bytes without decoding them.

- Added `encodeSerialisedEndorserBlock` and `decodeSerialisedEndorserBlock`, which write and read an endorser block's bytes CBOR-in-CBOR.
  The decoder rejects bytes beyond `maxEndorserBlockBytesSize` without decoding them.

- Added `endorserBlockBytes`, the bytes the LeiosDB stores for an endorser block.

- `Ouroboros.Consensus.Leios.Types` re-exports `Serialised`.

- Added `SerialisedEndorserBlock` to `Ouroboros.Consensus.Leios.Types`, `getKnownEndorserBlock` to `Ouroboros.Consensus.Storage.ChainDB.Impl.Query`, and `ResolveEndorserBlock`, `ExnUndecodableEndorserBlock` and `applyEndorserBlockIfCertified` to `Ouroboros.Consensus.Storage.LedgerDB.Forker`.

- `WhyNotCertifiable` moves to `Ouroboros.Consensus.Leios.Protocol`.
  `Ouroboros.Consensus.Protocol.PolyPraos` still exports it.
- `Ouroboros.Consensus.Leios.Protocol` exports `NotCertifiable`, the reason
  that `leiosAnnouncementToCertify` gives.
- `Ouroboros.Consensus.Protocol.PolyPraos` exports `certifiablePolyPraos`,
  the rule that `leiosHeaderChecks` applies, and `leiosHeaderChecks` for tests.

- db-analyser opens the node's LeiosDB and resolves the endorser blocks that blocks certify from it, so it replays blocks containing Leios certificates.

- New module `Ouroboros.Consensus.Util.SparseBitmap`: a non-empty, chunked
  sparse bitmap over the new `Ouroboros.Consensus.Util.NonEmptyBitmap`, with
  validated CBOR encode/decode, typed errors (`SparseBitmapError`,
  `SizedNEIntMapError`, both `Exception` instances, in place of ad hoc
  `String` messages), and property tests.
- New module `Ouroboros.Consensus.Util.NonEmptyBitmap`: a compact, non-empty
  bitmap over a `ByteArray` (the CIP-164 MSB-first bitfield representation),
  with its own property tests (`Test.Consensus.Util.NonEmptyBitmap`).
  Vendored from `Data.Bitmap.Strict.NonEmpty` in the unmerged cardano-base PR
  #700, since the `source-repository-package` pin on that branch only ever
  bought us this one module; `cardano-strict-containers` now points back at
  the regular CHaP release. Drop this copy and depend on the real module
  once #700 lands and releases.
- `Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies` adds
  `ExnLeiosFetchRequestInvariantViolated`, thrown via `throwSTM` in place of
  `error` if a `LeiosBlockTxsRequest`'s own invariants (non-empty offsets,
  offsets the bitmap can name) are ever violated -- not currently reachable
  by any input, since a job's offsets are always non-empty and within the
  bitmap's width by construction.

- `Ouroboros.Consensus.Tracing.LeiosFetch` formats the LeiosFetch messages a
  node sends and receives, with the fields of the Leios prototype's logs.

- The bytes of the endorser blocks and transactions the LeiosFetch client
  receives count as metrics, by whether they were invalid, evicted, good or
  extra: `leiosFetchBodyGoodBytes`, `leiosFetchTxsGoodBytes` and so on.

- Prepared forging: in each slot, and after each block it forges, the forging
  thread looks for the next slot it leads, up to a configured number of slots
  ahead. It prepares the block until that slot begins, and forges it then: it
  decides whether the block certifies, and takes the mempool's snapshot for
  the tip, or for the certified closure applied on it, as much as fits the
  block and the endorser block it announces.
- The leadership traces of a slot, `TraceStartLeadershipCheck` and
  `TraceNodeIsLeader` or `TraceNodeNotLeader`, come the lead slots
  (`rnPreparedForgingLeadSlots`) before the slot: the forging thread checks
  each slot once it is within the lead time, and updates the forge state then,
  which evolves the KES key. For a slot it does not lead, it traces nothing
  else.
- Preparing ahead traces `TraceForgeTickedLedgerState` and
  `TraceForgingMempoolSnapshot`, as forging without preparation does. The
  outcome of deciding whether the block certifies comes before the snapshot,
  and `TracePreparedTxs` after it, with how many transactions the block and
  its endorser block take.
- Added `firstLeadingSlot`, `prepareBlock`, `PreparedBlock` and `waitForSlot`.
- Forging without preparation takes the mempool's snapshot for as much as fits
  the block, within 0.1 seconds.

- New `BlockSupportsLeios` method `inlineEndorserBlockTxs`: puts an endorser block's transactions into the body of its CertRB. The header is unchanged, so its body hash no longer matches. Only Dijkstra supports it; the default returns `Left`.

- New `inlineCertifiedEbTxs` in `Ouroboros.Consensus.MiniProtocol.ChainSync.Server`: what the server sends for one block. If it can't add the transactions, it throws `CertRbWithoutEbTxs` with a `CertRbWithoutEbTxsReason`, which drops the client, not the node.

- New `LookupEndorserBlock m` and `lookupEndorserBlock` in `Ouroboros.Consensus.Storage.LeiosDB.API`: look up the endorser block at a point, giving `Nothing` if it or any of its transactions is missing.

- Support `NodeToNodeVersion` `NodeToNodeV_17` for Cardano and Shelley blocks.

- New module `Ouroboros.Consensus.Util.TimeBoundedLoop`: single-threaded
  time-capped iteration (`iterateUntilOrTimeout`, `foldOrTimeout`, and the
  `DoneType` and `StepCount` types that `TraceGetSnapshotFor` reports). The
  timeout is checked between steps and an in-flight step is not cancelled, so
  it is not suitable for defensive timeouts.
- Added `restrictValues'` to `Ouroboros.Consensus.Ledger.Tables.Utils`.
- The `tracing` sublibrary renders the new mempool event under the
  `Mempool.GetSnapshotFor` namespace (Debug), with metrics
  `mempoolGetSnapshotForLastDuration` (gauge, ms),
  `mempoolGetSnapshotForLastStepCount` (gauge),
  `mempoolGetSnapshotForEndReachedCount` (counter) and
  `mempoolGetSnapshotForTimeoutReachedCount` (counter).

- New in `Ouroboros.Consensus.Ledger.SupportsMempool`: `VersionWord16`, a
  major protocol version in 16 bits, and `toVersionWord16`, its conversion from
  a ledger `Version`.

- Taking a `PackedEndorserBlock` into the `LeiosTxCache`, and evicting one,
  takes time linear in its txs again instead of quadratic.

- Map `NodeToClientV_24` to `CardanoNodeToClientVersion20`, so nodes answer
  `GetStakePoolState` and `GetLeiosCommittee`, which were gated on a version
  above the latest one.

- `getSnapshotFor` re-applies the mempool's transactions also for the
  mempool's own state, instead of returning its own snapshot.

- Reading the mempool (`getSnapshot`, `getCapacity`, `getLeiosTxIndex`,
  `getSnapshotFor`) no longer blocks while `addTx`, `removeTxsEvenIfValid` or
  the background ledger sync holds the mempool's internal lock: readers now
  see the last committed state immediately through a new `StrictSVar`
  (`Ouroboros.Consensus.Util.MonadSTM.StrictSVar`), which pairs the mempool's
  lock (a `TMVar`) with an always-readable `TVar` kept in sync with every
  write. `Ouroboros.Consensus.Mempool.Impl.Common`'s `MempoolEnv` carries this
  `StrictSVar` as `mpEnvStateVar` instead of a `StrictTMVar`.
- `Ouroboros.Consensus.Util.MonadSTM.StrictSVar` gains `readSVarSTM`,
  `withSVar` and `withSVarAnd`; `Ouroboros.Consensus.Util.STM` re-exports the
  latter two alongside `withTMVar`/`withTMVarAnd`.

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

- The LeiosNotify server sends the votes that follow one another in the
  notification log in one `MsgLeiosVotes`, up to `maxLeiosVotesPerMessage`, so
  a peer that lags behind catches up in fewer messages.
- Add `flushVotesNotifyLog`, which takes the votes at a cursor without waiting.

### Patch

- Apply Peras-specific message byte limits to certificate and vote diffusion,
  including object ID requests and replies, batched objects, and CBOR framing.

- `Ouroboros.Consensus.Storage.ChainDB.Impl.Background` now builds the chain
  selection starvation tracer with `(>$<)` instead of `mkTracer`, so that it
  inherits whether the underlying ChainDB tracer emits at all.

- Traces for `PerasVoteDB.AddVote` and `PerasCertDB.AddCert` now also print the vote and certificate being added, respectively.

- An acquisition emitted after the ChainDB pruned past its endorser block's
  point no longer adds the endorser block back to the ChainDB's acquired ones.

- Force evaluation of busy counter in LeiosNotify server.

- Prevent duplicate LeiosFetch acquisition notifications when a thread is
  cancelled while acquiring an endorser block or its transactions.

- A node that uses kes-agent now shuts down on SIGINT and SIGTERM, and reconnects to kes-agent after 10 seconds instead of about 116 days.

- The Dijkstra transaction measure counts the reference scripts of its
  sub-transactions too, as the ledger does. Before, a forged block or endorser
  block could exceed the ledger's reference script limits.

- Reuse the ledger's memoized transaction `ByteArray` for the Leios Mempool
  index instead of copying through a `ByteString`.

- The forge validates the header of the block it forged before announcing the
  endorser block or adding the block to the ChainDB. A block with an invalid
  header is traced as `TraceForgedInvalidBlock` and dropped, so that peers do
  not disconnect from the node.

- Prioritize endorser blocks named by verified certificates above all other
  LeiosFetch work, oldest first, including while syncing.

- Keep the LeiosFetch initiator's ingress limit unchanged at 66 MB. Reduce
  only the responder's limit, from 66 MB to 1 MB, allowing for an honest
  downstream peer's pipelined requests.

<a id='changelog-5.5.0.0'></a>
## 5.5.0.0 -- 2026-11-25

### Breaking

- Move the transaction-submission logic version argument from
  `Ouroboros.Consensus.Network.NodeToNode.mkHandlers` to `Ouroboros.Consensus.Node.mkNodeKernelArgs`.
  Callers that construct `NodeKernelArgs` directly set its `txSubmissionLogicVersion` field.

- Bump `ouroboros-network` to `^>=2.1`, `cardano-diffusion` to `^>=1.4` and
  `network-mux` to `^>=1.1`.

<a id='changelog-5.4.0.1'></a>
## 5.4.0.1 -- 2026-11-16

### Patch

- When using the LSM backend: the time a thread is waiting for IO to be
  completed no longer will be accounted as IOWAIT.

<a id='changelog-5.4.0.0'></a>
## 5.4.0.0 -- 2026-11-04

### Breaking

- `Ouroboros.Consensus.Storage.ChainDB.Impl.Query.getPerasVotingView` and
  `getTimeResolutionContext` no longer take a `LedgerConfig` argument; they read
  the ledger config from the `ChainDbEnv`, like the other ChainDB queries.

- Bump `cardano-ledger-core` to `^>=1.23`, `cardano-ledger-alonzo` to `^>=1.18`
  and `cardano-ledger-dijkstra` to `^>=0.5`.

### Non-Breaking

- The ChainDB no longer keeps its arguments reachable for its whole lifetime.
  The Peras voting view and time resolution context handles took the ledger
  config from the arguments in a closure that is only evaluated when the handle
  is used, so until then (with Peras disabled, forever) it kept the arguments
  reachable, including the LedgerDB's `lgrGenesis` and with it the genesis
  ledger state and its tables. On networks with a large genesis UTxO or
  delegation set this cost several hundred MiB of live data.

<a id='changelog-5.3.0.0'></a>
## 5.3.0.0 -- 2026-10-30

### Breaking

- `newSnapshotRequestQueue`, `snapshotRequestInFlight` and
  `tryEnqueueSnapshotRequest` now require `MonadSTM` instead of `MonadMVar`, and
  `withSnapshotRequest` and `tryWithSnapshotRequest` require `MonadSTM` and
  `MonadMask` instead of `MonadMVar` and `MonadThrow`.
- `GsmNodeKernelArgs` has a new field `gsmHasBeenCaughtUp`, and
  `mkNodeKernelArgs` takes the `HasBeenCaughtUp` to put there, after the
  `MarkerFileView`.

### Non-Breaking

- The snapshot request queue no longer keeps a request reachable while it is
  being served. It used to stay in the queue until the snapshots were written,
  which kept whatever writing them evaluated reachable too, in particular the
  serialised snapshot already written to disk, so live memory grew by about the
  snapshot's size during every write. The queue is still occupied, and still
  accepts no other request, for the whole delay and write.
- The node writes ledger snapshots as soon as they are requested until it has
  been caught up, and only waits out the randomised snapshot delay from then on,
  even if it falls behind again. While syncing, the ledger state a delayed
  snapshot pins stayed alive for the whole delay, sharing little with the
  current one by the time it was written.
- New `ChainDbSpecificArgs` field `cdbsDelaySnapshots`, asked whenever a
  snapshot request is served, to decide whether to wait out the delay. It
  defaults to always delaying, as before; the node sets it with
  `delaySnapshotsOnceCaughtUp`.
- New `HasBeenCaughtUp`, which records whether the GSM has been in `CaughtUp`
  since the node started (`newHasBeenCaughtUp`, `recordGsmState`,
  `hasBeenCaughtUp`, `awaitHasBeenCaughtUp`).

### Patch

- The forging thread emits `TraceForgingMempoolSnapshot` once it has computed
  the mempool snapshot to forge with, instead of before, so that the time it
  takes is not attributed to forging the block.

<a id='changelog-5.2.0.0'></a>
## 5.2.0.0 -- 2026-10-23

### Breaking

- Bump `ouroboros-network` to `^>=2.0` and `network-mux` to `^>=1.0`.

### Patch

- Regenerate the Shelley and Cardano serialisation golden files.
  `cardano-ledger-binary-1.10.1.0` now encodes IPv4 relay addresses in network
  byte order, which changes the bytes, hashes and signatures of the example
  blocks and headers.

<a id='changelog-5.1.0.2'></a>
## 5.1.0.2 -- 2026-10-15

### Patch

- The `tracing` sublibrary renders the Dijkstra ledger predicate failures
  (`DijkstraLedgerPredFailure`, `EntitiesPredFailure`, `DijkstraGovPredFailure`,
  `DijkstraGovCertPredFailure`, `DijkstraPoolPredFailure`,
  `DijkstraBbodyPredFailure`, `DijkstraUtxoPredFailure` and
  `DijkstraUtxowPredFailure`). Their `LogFormatting` instances used to call
  `error`, so tracing a Dijkstra block that failed validation crashed the thread
  that forced the message.

<a id='changelog-5.1.0.1'></a>
## 5.1.0.1 -- 2026-10-09

### Patch

- `db-truncater` exposes a new flag `--leios`. With it, the tool requires the
  `leios.vol.db` and `leios.imm.db` files under `--db` and truncates them along
  with the ImmutableDB. Without it, the LeiosDB is neither required nor touched.
  This is a temporary flag until consensus always runs with a LeiosDB.

<a id='changelog-5.1.0.0'></a>
## 5.1.0.0 -- 2026-10-06

### Breaking

- `TraceSnapshotEvent` has a new constructor, `ConfiguredSnapshotPolicy`, traced
  once when the ledger database is opened. It carries a `SnapshotPolicyInfo`,
  built by the new `snapshotPolicyInfo`: the security parameter, the policy as
  configured, the interval resolved into slots, and the slot length of the era
  the tip is in.

### Non-Breaking

- New `SnapshotPolicyMismatch` and `snapshotPolicyMismatches`, which say whether
  the write delay or the rate limit is at least as long as the interval, once
  the interval is converted to wall-clock time by the new
  `snapshotPolicyIntervalTime`. The interval is counted in slots while the delay
  and the rate limit are in seconds, so settings that suit mainnet can be wrong
  on a network with shorter slots, with no value having been changed. A node
  started from a configuration file always receives a concrete interval, 86400
  slots unless that file says otherwise (see #2355), so this is what a testnet
  gets when its snapshot settings are left unset.
- The `tracing` library reports the policy at startup, with the interval in
  slots and in wall-clock time at the slot length of the era at the tip. A
  policy with a mismatch is traced under its own namespace,
  `ImplausibleSnapshotPolicy`, at `Warning`, and names the settings to put right,
  so the consequence reaches the operator rather than waiting to be noticed in
  the snapshot timings.

<a id='changelog-5.0.0.0'></a>
## 5.0.0.0 -- 2026-10-02

### Breaking

- Added `hardForkEqGenTxId` and `hardForkCompareGenTxId` to the `CanHardFork`
  class. The `Eq` and `Ord` instances for `OneEraGenTxId` (and hence for
  `TxId (GenTx (HardForkBlock xs))`) now delegate to them, so each hard fork
  chooses how to compare its transaction ids. The methods have no default, so
  existing `CanHardFork` instances must supply them; the exported `rawHashNS`
  is the raw-hash implementation the non-optimizing instances reuse.
- The HFC mempool no longer translates a transaction through every intermediate
  era when it injects it into the current era. It now encodes the transaction in
  its origin era and decodes it in the target era, which changes the API:
  - `hardForkInjectTxs` is deleted from `CanHardFork`.
  - The `TranslateEra` instances for `(GenTx :.: ShelleyBlock proto)` and
    `(WrapValidatedGenTx :.: ShelleyBlock proto)` are deleted.
  - `InjectTxs.hs` keeps only `matchTx` and `rematchValidatedTxs`.
  - `SingleEraBlock` now requires `From|ToCBOR (GenTx blk)`.
  - `TraceMempoolRemoveTxs` and `TraceMempoolManuallyRemovedTxs` now carry a
    `GenTx blk` instead of a `Validated (GenTx blk)`.
- Add phantom `blk` type parameter to V1 `PerasVote` and `PerasCert`.
- Add phantom `blk` type parameter to `PerasParams`.
- Extract `PerasRoundLength` from the Peras parameter bundle.
- Rename "stake" to "weight" terminology in:
  - `PerasQuorumStakeThreshold` → `PerasQuorumWeightThreshold`, and
  - `PerasQuorumStakeThresholdSafetyMargin` → `PerasQuorumWeightThresholdSafetyMargin`.
- Rename `mkPerasParameters` into `defaultPerasParameters`.
- Replace the optional `boundPerasRound` field of `Bound` with a mandatory `boundNextPerasRound`, changing its CBOR encoding.
- Add a new method `getShelleyEraPerasRoundLength` to the `ShelleyBasedEra` class to resolve the Peras round length of the corresponding era. Defaults to `NoPerasEnabled`.
- Tweak `shelleyEraParams` to take `Proxy era` argument (under a new `ShelleyBasedEra era` constraint) to avoid always hardcoding `NoPerasEnabled` when building a new `EraParams`.
- `PerasVoteId` now uses a `SeatIndex`-based voter ID and no longer has a phantom
  `blk` index. The old `KeyHash`-based `PerasVoterId` is gone, as every call site
  already used `PerasSeatIndex`.
- Replaced these Peras types and classes:
  - the `PerasCfg` associated type of `BlockSupportsPeras`, by `PerasParams` itself,
  - `HasPerasCert*` and `HasPerasVote*`, by `IsPerasCert` and `IsPerasVote`,
  - `PerasValidationErr` and `PerasForgeErr`, by `PerasError`,
  - `PerasVoteStake`, by `VoteWeight`, and
  - `ValidatedPerasVotesWithQuorum`, by `PerasVoteCollection` and `PerasVoteCollectionWithQuorum`.
- Refine the Peras voting API to track the candidate block.
- Refine the Peras certificate inclusion API to require the latest seen certificate when constructing an inclusion view.
- Replaced `ChainDB.getLatestPerasCertRound` with temporary `Nothing` placeholder.
- Removed the unused `LedgerSupportsPeras blk` type class. The new
  `LedgerStateSupportsPeras` class, listed under Non-Breaking, takes its place.
- Removed `shelleyLedgerLatestPerasCertRound` from the Shelley ledger state.
- Add `perasState` field of type `PerasState` to `ExtLedgerState` (decoder remains backwards compatible).
- `LedgerDbSerialiseConstraints` now require `Typeable` evidence for Peras types plus `ToCBOR`/`FromCBOR` for the Peras voting committee.
- Ticking the `ExtLedgerState` now requires `StateSupportsPerasEpochContext` as a superclass constraint in several places (notably `IsLedger` and `ApplyBlock`). The actual ticking is temporarily disabled to avoid forcing new Peras-related epoch-length constraints on the next node release.
- Reworked `BlockSupportsPeras` around the Peras epoch context:
  - It gained the `PerasEpochContext` type and the `PerasCrypto`,
    `PerasVotingCommitteeScheme` and `PerasError` associated types.
  - Forging and verifying Peras votes and certificates now go through
    `PerasEpochContext`.
  - The new `defaultForgePerasVoteIfEligible`, `defaultVerifyPerasVote`,
    `defaultForgePerasCert` and `defaultVerifyPerasCert` helpers implement the
    reworked methods.
  - The degenerate instance is replaced by explicit block- and era-specific
    instances.
- `Ouroboros.Consensus.Block.Forging.forgeBlock` takes a `ForgeBlockArgs blk`
  record instead of positional arguments. The record carries an optional
  `PerasCert` in its `fbPerasCert` field.
- The Mithril snapshot policy (which is also the default policy) now takes a
  snapshot every `40 * k` slots with no offset, instead of every 432,000 slots
  with an offset of 388,800. On mainnet this is one snapshot a day, one of every
  five landing on a Shelley epoch boundary. Accordingly:
  - `sfaInterval` is now a `SnapshotInterval`, which is either
    `DefaultSnapshotInterval` (`40 * k` slots, resolved via
    `resolveSnapshotInterval` once the `SecurityParam` is known) or an explicit
    `RequestedSnapshotInterval`.
  - `defaultSnapshotPolicy` and `sanityCheckSnapshotPolicyArgs` now take a
    `SecurityParam`.
- The `ChainDB` now serves snapshots from a queue in a dedicated background
  thread, which also decouples LedgerDB garbage collection from the randomly
  delayed snapshotting:
  - `LedgerDB.tryTakeSnapshot` no longer writes any snapshot itself. It only
    enqueues a `SnapshotRequest` on the new `LedgerDB.snapshotRequestQueue`, and
    it lost its "copy blocks" and "random delay" arguments, which that thread now
    supplies.
  - `ChainDB.Internal.intTryTakeSnapshot` lost its arguments for the same reason.
    It now enqueues a request and serves it synchronously, without copying blocks
    to the ImmutableDB or delaying.
- Pruned every node-to-client version below `NodeToClientV_23`, which first
  shipped in `cardano-node` 10.7.0. `supportedNodeToClientVersions` now offers
  `NodeToClientV_23` only, `ShelleyNodeToClientVersion` has the single
  constructor `ShelleyNodeToClientVersion15`, and `CardanoNodeToClientVersion19`
  is the only Cardano version left. What went with them:
  - `NodeToClientV_16` and `NodeToClientV_17`, introduced by `cardano-node` 9.0.0
    and 9.2.0, and `NodeToClientV_18` through `NodeToClientV_22`, introduced by
    `cardano-node` 10.x.
  - `ShelleyNodeToClientVersion8` and `ShelleyNodeToClientVersion9`, and the
    `CardanoNodeToClientVersion12` and `CardanoNodeToClientVersion13` pattern
    synonyms.
  - The queries that no version could reach any more:
    `GetProposedPParamsUpdates`, `GetStakeDistribution` (use
    `GetStakeDistribution2`) and `GetPoolDistr` (use `GetPoolDistr2`). Their CBOR
    tags 4, 5 and 21 are now rejected.
  - `GetLedgerPeerSnapshot'` and its `GetLedgerPeerSnapshot` pattern synonym,
    merged back into a plain `GetLedgerPeerSnapshot` constructor without the
    version-discriminating `Bool`. The pre-`ShelleyNodeToClientVersion15`
    encoding of tag 34 (a 1-element list) is no longer decoded.
  - `Ouroboros.Consensus.Shelley.Ledger.Query.Types` and
    `Ouroboros.Consensus.Shelley.Ledger.Query.LegacyPParams`, which only existed
    to serve the removed queries and the pre-`ShelleyNodeToClientVersion13`
    `PParams` encoding. `ShelleyCompatible` no longer carries the
    `ToCBOR`/`FromCBOR (LegacyPParams era)` constraints.
  - `LegacyShelleyGenesis`, `encodeLegacyShelleyGenesis` and
    `decodeLegacyShelleyGenesis`, which the module
    `Ouroboros.Consensus.Shelley.Ledger.Query.LegacyShelleyGenesis` no longer
    exports, although the module remains. They encoded `ShelleyGenesis` as a
    15-field record using the pre-node-10.5 `LegacyPParams` encoding, only
    reachable from `GetGenesisConfig` on the removed versions.
  - `ledgerPeerSnapshotSupportsSRV`, which
    `Ouroboros.Consensus.Shelley.Ledger.NetworkProtocolVersion` no longer
    exports, although the module remains. `ouroboros-network` dropped
    `LedgerPeerSnapshotSRVSupport` along with the `LedgerPeerSnapshotV2` snapshot
    encoding, so `encodeLedgerPeerSnapshot` no longer takes an SRV-support
    argument. Only `ShelleyNodeToClientVersion11` through `14` produced that
    encoding, so what `ShelleyNodeToClientVersion15` puts on the wire is
    unchanged.
  - `QueryVersion1` and `QueryVersion2`, leaving `QueryVersion3` as the only
    constructor of `QueryVersion`. `nodeToClientVersionToQueryVersion` maps only
    `NodeToClientV_23`, so nothing reached them. The bounds in
    `queryIsSupportedOnVersion` and the checks in `queryDecodeNodeToClient` now
    all refer to `QueryVersion3`.

  This narrows `NodeToClientV_23` itself: a peer that sent CBOR tag 4, 5 or 21,
  or the one-element form of tag 34, previously got an answer, because the
  supported-version check runs only in the client-side encoder and the decoder
  never sees the negotiated version. The decoder now rejects all four.
  No shipped client emits any of them. Our encoder already refused tags 4, 5 and
  21 at `ShelleyNodeToClientVersion15`, so only a client with its own codec could
  send those. The one-element form of tag 34 came from the deprecated
  `GetLedgerPeerSnapshot'` applied to `False`. Every in-org client uses the
  `GetLedgerPeerSnapshot` pattern synonym instead, which is that constructor
  applied to `True`, so it sends the two-element form.
  A peer that sends one of these anyway gets a decode failure, which terminates
  the whole node-to-client connection rather than that one query, as the
  mini-protocol has no per-query error message.
- Add `TraceMempoolCapacityChanged` to `TraceEventMempool`.
  The mempool emits it when a sync with the ledger changes the capacity.
  The `Eq` and `Show` instances of `TraceEventMempool` now also require `Eq (TxMeasure blk)` and `Show (TxMeasure blk)`.
- Added `TxEbMeasure`, `txEbMeasure`, `ebCapacityTxMeasure` and `mempoolEbReservation` to the `TxLimits` class.
  They state the size a transaction takes in a Leios endorser block, the endorser-block capacity a ledger state allows, and the `TxMeasure` of the transactions an endorser block holds.
  They have no defaults, so every `TxLimits` instance must supply them.
  - In every Cardano era before Dijkstra, the endorser-block measure of a transaction is its `TxMeasure`, `mempoolEbReservation` is the identity, and the endorser-block capacity is zero.
  - In Dijkstra, the endorser-block measure is `DijkstraEbMeasure`.
    It holds the `TxMeasure` of the transactions an endorser block holds, and the size of their references in the endorser block.
    A Dijkstra transaction costs its `TxMeasure`, and `encodeLeiosEbItemSize` of its byte size for its reference.
    The Dijkstra endorser-block capacity reads `maxEndorserBlockTxsSize`, `maxEndorserBlockExUnits`, `maxRefScriptSizePerEndorserBlock` and `maxEndorserBlockReferencesSize` from the protocol parameters.
    The references capacity is `maxEndorserBlockReferencesSize` minus `encodeLeiosEbMaxFramingSize`, the largest header that `encodeLeiosEb` writes before the references.
    The Dijkstra `mempoolEbReservation` returns the `TxMeasure` part of a `DijkstraEbMeasure`.
- `computeMempoolCapacity` adds one endorser block to each block it counts.
  The default mempool capacity is now 2 × (block capacity + `mempoolEbReservation` of `ebCapacityTxMeasure`).
  Only the Dijkstra mempool capacity changes, because every other era has a zero endorser-block capacity.
- Added `HardForkTxEbMeasure`, `hardForkInjTxEbMeasure`, `hardForkTxEbMeasure` and `hardForkMempoolEbReservation` to the `CanHardFork` class.
  They let the combinator carry the endorser-block measure across eras.
  For the Cardano eras, `HardForkTxEbMeasure` is `DijkstraEbMeasure`, and a transaction from an era before Dijkstra costs nothing for its reference.
  They have no defaults, so existing `CanHardFork` instances must supply them.
- Replaced `snapshotTake` in `MempoolSnapshot` with `snapshotPartition`.
  It takes a block capacity and an endorser-block capacity.
  It returns the greatest prefix whose `TxMeasure` fits the block capacity, then the greatest run of the following transactions whose `TxEbMeasure` fits the endorser-block capacity, each with its total size.
  The forge passes a zero endorser-block capacity, so it selects the same transactions as before.
- Replaced `TxMeasureWithDiffTime` and `forgetTxMeasureWithDiffTime` with the `MempoolMeasure` record.
  Its fields are `mmTxMeasure`, `mmTxEbMeasure` and `mmDiffTime`.
  `TraceForgedBlock` now carries a `MempoolMeasure`.
- Added `splitAfterTxSizeOn` to `Ouroboros.Consensus.Mempool.TxSeq`.
  It bounds only a projection of the summed measure.

### Non-Breaking

- Introduce the `EraIndexed` wrapper, which annotates a type with the era a query
  resolves in, and `runQueryEraIndexed`, a generalization of `runQuery`.
- Reshape the `CryptoSupportsVotingCommittee` class:
  - the `VotingCommittee` data family moves out of it,
  - the `voteTarget` and `compareVotesById` helpers move into it, and
  - the voting committee types, keys and errors derive `FromCBOR`, `ToCBOR`,
    `NoThunks`, `Generic` and `Exception`.
- Change `VoteWeight` to represent the relative (normalised) voting power of a voter w.r.t. the rest of the committee.
- Implement orphan `FromCBOR`/`ToCBOR` instances for `Nonce`, as well as `NoThunks` for `Array`.
- Introduce the `IsPerasVote`, `IsPerasCert` and `IsPerasError` type projection
  classes, and the `V1.PerasError` type.
- Add auxiliary `ChainDepStateSupportsPeras` typeclass to extract epoch nonce from either ticked or unticked chain dependent states.
- Add new `TargetCommitteeSize` Peras parameter.
- Add auxiliary `LedgerStateSupportsPeras` typeclass to extract `PoolDistr` and
  `PerasParams` from either ticked or unticked ledger states. It takes the place
  of the removed `LedgerSupportsPeras blk` class, listed under Breaking.
- Extend the hard fork history API:
  - `eraEndToBound` and `summaryPerasBounds` on the summary.
  - The `slotToPerasRoundNo'`, `perasRoundNoToPerasRoundLength` and
    `epochToPerasRoundInfo` queries, together with the `EpochToPerasRoundInfo`
    type.
  - `TimeResolutionContext` and the
    `runQueryWithContext`/`runQueryEraIndexedWithContext` helpers, which run
    these queries against the ledger state.
- Expose `LSM.DiskCachePolicy` as a parameter of the `LSM` ledger DB backend (`LSMArgs`), allowing callers to control whether UTxO table reads/writes go through the OS page cache.
- Introduce the `Ouroboros.Consensus.Peras.Context` module, providing the machinery to resolve Peras round numbers into their epoch-dependent context (voting committee and Peras parameters).
- Add `BoundedPerasEpochContext`, `PerasEpochContextResolver` (a two-epoch sliding window), and their `PerasEpochContextResolverHandle`, together with `initPerasEpochContextResolver`, `tickPerasEpochContextResolver`, `resolveRoundNo` and `withResolvedRoundNo`.
- Add the `StateSupportsPerasEpochContext` typeclass and `mkBoundedPerasEpochContextWith` to extract epoch contexts from the node state.
- Introduce the HFC plumbing for the Peras types:
  - the type family wrappers `WrapPerasVote`, `WrapPerasCert`, `WrapPerasError`,
    `WrapPerasCrypto`, `WrapPerasVotingCommitteeScheme`, `WrapPerasPrivateKey`
    and `WrapPerasVotingCommittee`,
  - the n-ary sum wrappers `OneEraPerasVote`, `OneEraPerasCert`,
    `OneEraPerasError`, `OneEraPerasCrypto` and
    `OneEraPerasVotingCommitteeScheme`,
  - the `PerEraPerasPrivateKey` and `HardForkPerasError` types, and
  - the Void-based types and instances `VoidPerasVote`, `VoidPerasCert`,
    `VoidPerasError`, `VoidPerasCrypto` and `VoidPerasVotingCommitteeScheme`,
    for a block that does not support Peras.
- Move n-ary sum serialisers `encodeNS`/`decodeNS` from `Ouroboros.Consensus.HardFork.Combinator.Serialisation.Common` to `Ouroboros.Consensus.HardFork.Combinator.AcrossEras` (still re-exported from `Common`).
- Added `snapshotFromIS`, which builds a `MempoolSnapshot` from the mempool's
  internal state in constant time by reusing the transaction sequence
  (`isTxs`) and the cached transaction ids (`isTxIds`) it already maintains.
  `getSnapshot` and the fast path of `getSnapshotFor` use it. They no longer
  rebuild the mempool contents on every call, which was quadratic in the size of
  the mempool.
- Add the `ChainDB` handles that serve the Peras queries:
  `getPerasEpochContextResolverHandle` for Peras vote validation and certificate
  forging, `PerasVotingViewHandle` for voting views, `PerasCertInclusionViewHandle`
  for certificate inclusion views, and a handle for time-resolution queries. The
  view handles compute their view over STM, and
  `mkPerasEpochContextResolverHandle` builds a `PerasEpochContextResolverHandle`
  from the extended ledger state.
- Add tracers for the Peras vote forging and certificate inclusion events,
  `TracePerasVoteForgingEvent` and `TracePerasCertInclusionEvent`.
- Define `PerasState` type containing a `PerasEpochContextResolver` and the round number of the latest certificate on chain.
- Add `distribHardForkPoint` and `injectHardForkPoint` helpers to transform between HFC and single-era points.
- Add empty `StateSupportsPerasEpochContext` instances for Byron, Shelley and the HFC blocks.
- Decoupled mempool snapshot readers and adders from ledger revalidation. On a
  tip change, `implSyncWithLedger` now revalidates the mempool off the state
  lock against a `readTMVar` snapshot and holds the lock only for a bounded
  residual reapply before committing, instead of revalidating the whole mempool
  under the lock. The committed state is byte-identical to a full revalidation;
  the sync retries under the lock if the tip moved or a transaction was
  force-removed while it worked off the lock. This bounds `getSnapshot` latency
  independently of mempool occupancy (seconds down to tens of milliseconds at
  high occupancy) at no ingestion cost.
- Update cardano-ledger: replace deprecated `Validated` type with `ValidatedTx`,
  update `GetPoolDistr2` result type to `QueryResultPoolDistr`, remove
  `EncCBORGroup` constraint from `ShelleyCompatible`, and fix
  `UpgradeDijkstraPParams` and `StakePoolParams` with new protocol parameter
  fields.
- Added `encodeShelleyGenesisNoExtraConfig` and `decodeShelleyGenesisNoExtraConfig`
  to `Ouroboros.Consensus.Shelley.Ledger.Query.LegacyShelleyGenesis`. They encode
  and decode `ShelleyGenesis` with 15 fields.
- Added a new public sublibrary `ouroboros-consensus:tracing`, holding the
  `LogFormatting` and `MetaTrace` instances for Consensus types. These were in
  `cardano-node`, and now live next to the types they describe, so that a change
  to a traced type and the change to its rendering land in the same commit.
  The sublibrary also exports `Ouroboros.Consensus.Tracing.HasIssuer`, the
  `HasIssuer` class and its instances, and `Ouroboros.Consensus.Tracing.KESInfo`,
  moved over from `cardano-node` for the same reason.
  Compared to the instances in `cardano-node`:
  - At `DDetailed`, the `tx` field of a transaction is now the hex-encoded CBOR
    of the transaction instead of its `Show` rendering. For Shelley-based eras
    this is the ledger `Tx` serialised at the era's protocol version, which
    reproduces the received bytes of the body, witnesses and auxiliary data. For
    Byron it is the annotated bytes of the mempool payload, which are its
    canonical encoding. This affects every mempool trace that carries a
    transaction.
  - `TraceMempoolRejectedTx` now includes `errdetails`, the source of the
    rejection, at every detail level, not only at `DDetailed`.
  - `Point` and `RealPoint` now have a `forHuman` rendering, "<hash> at slot
    <slot>".
  - `Ouroboros.Consensus.Tracing.Render` no longer exports `renderTip`,
    `renderTipForDetails` or `renderSlotNo`, which no instance used, nor
    re-exports `showT`, which is available from `Cardano.Logging`.
  - Fixed `MetaTrace` delegation to nested namespaces. The LSM backend
    namespaces under `LedgerEvent.Flavor.V2.BackendTrace` are now documented,
    and the privacy and detail level of `AddBlockEvent.AddBlockValidation`,
    `ImmDbEvent.ChunkValidation` and `ImmDbEvent.CacheEvent` namespaces are now
    taken from the nested tracer instead of the default.
- Add `publicKeyFromLedgerBlsKey`/`rawPublicKey` conversions between Ledger and Consensus committee BLS keys.
- Add `mkProofOfPossession`/`rawProofOfPossession` conversions between Ledger and Consensus committee PoPs.
- Add `PerasVotingCommitteeScheme` alias for `WFALS`.
- Add `V1.mkVotingCommitteeInput` implementation for `WFALS`.
- Rewire `DijkstraEra` to use V1 (production) Peras types and WFALS.
- Seed initial stake snapshots in experimental hard forks in epochs 0 or 1
  (`CardanoTriggerHardForkAtEpoch`). This is useful for integration and
  end-to-end tests that otherwise need to wait for at least the third epoch,
  before the initial stake distribution comes into effect.
- Add module `Ouroboros.Consensus.NodeKernel.Forge` extracting the block-forging
  logic from `Ouroboros.Consensus.NodeKernel`.
- `Ouroboros.Consensus.Byron.Node` now exports `defaultByronProtocolVersion` and
  `defaultByronSoftwareVersion`, the values to announce in forged Byron blocks
  when nothing else specifies them.
  These used to come from the `LastKnownBlockVersion-Major`, `-Minor`, `-Alt`
  and `ApplicationVersion` keys. `cardano-config` retired all four as obsolete,
  stripping them from a configuration it migrates, on the grounds that the
  values are consensus defaults, so this is where they now live.
  Only a block producer reads them: they reach `headerProtocolVersion` and
  `headerSoftwareVersion` of the blocks it forges, and nothing validates against
  them.
- Added `WrapTxEbMeasure` to `Ouroboros.Consensus.TypeFamilyWrappers`.
- Added `Ouroboros.Consensus.Leios.Types` (EB, RB and tx hashes, `LeiosPoint`,
  `LeiosEb`).
- Added `Ouroboros.Consensus.Storage.LeiosDB`, the Leios endorser-block store:
  a SQLite implementation split into a volatile and an immutable partition file
  with mark-and-sweep garbage collection, and an in-memory implementation for
  tests and tools.
- `db-truncater` now truncates the `leios.vol.db` and `leios.imm.db` files under `--db`.
- Added `encodeLeiosEb`, `encodeLeiosEbMaxFramingSize` and `leiosReferencesCapacity` to `Ouroboros.Consensus.Leios.Types`.
  The mempool charges each transaction `encodeLeiosEbItemSize`, and the endorser-block capacity subtracts `encodeLeiosEbMaxFramingSize`.
- The tools that take a node configuration file now read it through
  `cardano-config`, which changes how they treat a configuration that worked
  before:
  - Every genesis file must come with its hash. A configuration naming
    `ShelleyGenesisFile` without `ShelleyGenesisHash` no longer resolves, and
    the same holds for Byron, Alonzo and Conway, whose hashes used to be
    optional or ignored. This includes stub configurations.
  - `TestEnableDevelopmentHardForkEras` is gone. It is reported as an
    unrecognised key and ignored, so the experimental era is off. Its
    replacement, `ExperimentalHardForksEnabled`, also needs a
    `DijkstraGenesisFile` and a `DijkstraGenesisHash` when it is true.
  - With `ExperimentalHardForksEnabled` off, a named `DijkstraGenesisFile` is
    ignored and the default Dijkstra genesis is used, as cardano-node does.
  - With `ExperimentalHardForksEnabled` off, the greatest protocol version is
    that of the era before the experimental one, as cardano-node does. The tools
    used to announce the experimental era regardless, so db-synthesizer could
    forge in an era a node reading the same configuration would not.
- db-synthesizer now decodes its forging credential files with `cardano-keys`,
  instead of a copy of `cardano-api`'s key types vendored into
  `unstable-cardano-tools`, which is removed. The files it accepts are the same
  (text envelopes for the operational certificate and the VRF and KES keys, the
  bulk credentials file, and the Byron signing key and delegation certificate),
  but the errors it reports for a file it cannot decode are now
  `cardano-keys`' own.

### Patch

- Made the `Eq`/`Ord` comparisons of `TxId (GenTx (HardForkBlock xs))`
  allocation-free for the Cardano eras, on every comparison rather than only
  same-era ones. The Cardano instance reads the transaction id hash as four
  machine words and compares them in registers, instead of serialising both ids
  to their raw hash. The ordering is unchanged.
- Enable Dijkstra HardFork trigger.
- Bump `resource-registry` dependency to 0.4.0.0.
- The associated types in `BlockSupportsPeras` (`PerasCert`, `PerasVote`, and the new `PerasError`) are now injective type families.
- Simplify Peras vote aggregation state to use `PerasVoteCollection` and `PerasVoteCollectionWithQuorum` directly.
- Fixed the `GetGenesisConfig` node-to-client query. `cardano-ledger-shelley`
  1.19.0.0 added the `sgExtraConfig` field to `ShelleyGenesis` and grew the CBOR
  record from 15 fields to 16, under a fixed node-to-client version. The node now
  encodes and decodes 15 fields again. `compactGenesis`
  erases `sgExtraConfig`, so the reply carries no less data than before.
- Tightened the strictness of the Peras types:
  - strict fields across Peras epoch/state, WFA stake distribution, mock
    votes/certificates, ledger, and error types,
  - a strict `Either` in place of a lazy one in the Peras vote aggregator,
  - `StrictMaybe` for the `PerasCertDB` internal latest certificate storage, and
  - a strict `Map` in place of `NonEmpty` for the mock committee weight
    distributions.

  The new strict types carry the `NoThunks` and `Generic` instances they need.
- Fix a bug on `slotToPerasRoundNo'` that would prevent the query from traversing beyond the first Non-PerasEnabled era.

<a id='changelog-4.0.0.0'></a>
## 4.0.0.0 -- 2026-07-30

### Breaking

- LedgerDB: implemented *predictable* snapshots, i.e. different nodes with the
  same configuration will now create snapshots for the same slots.
  See 'SnapshotPolicyArgs' for more details.
- Added support for `NodeToNodeV_16`
- Rely on a new version of `ouroboros-network` with support for ObjectDiffusion mini-protocol
- Modify `Ouroboros.Consensus{.Node,.Node.Tracer,.Network.NodeToNode}` to wire-in PerasCertDiffusion similarly to other mini-protocols (e.g. TX-submission)
- Add modules `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion{.Inbound,.Outbound}` with implementations of the ObjectDiffusion protocol (quite similar/inspired from TX-submission, except that client = inbound, server = outbound)
- Add module `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.API` defining `ObjectPool{Reader,Writer}` interfaces, through which ObjectDiffusion accesses/stores the objects to send/that have been received.
- Add modules `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.PerasCert` and `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.PerasCert` containing definitions specific to `PerasCert` diffusion through the ObjectDiffusion mini-protocol
- Modify `Ouroboros.Consensus.Node.Serialisation` to add CBOR serialisation (`SerialiseNodeToNode`) for `Point blk`, `Tip blk`, and `PerasCert blk`
Introduced a configurable randomised delay before taking ledger state snapshots.
- Renamed `ldbLastSnapshotWrite` to `ldbLastSnapshotRequestedAt`
- Added a `delay` argument to `implTryTakeSnapshot`.
- Renamed `ledgerDbMaintenaceThread` to `ledgerDbMaintenanceThread`
- `PerasVoteDB` exceptions are now given proper handlers at the node level
- `PerasCertDB`: API reworked entirely, with more consistency w.r.t. in-memory/on-disk side effects
- `ChainDB` API: remove `getPerasCertSnapshot`, add `getLatestPerasCertSeen`, `getLatestPerasCertOnChainRound`, `getPerasCertsAfter`, `getPerasCertIds`, `addPerasVoteWithAsyncCertHandling`, `getPerasVotesAfter`, `getPerasVoteIds`
- `ChainDB` state: now contains a `PerasVoteDB` field (in addition to the already existing `PerasCertDB` one). Modify `ChainDbArgs` accordingly
- Eta-expand `l` over `blk` for some classes and data/type families. In particular
  - `LedgerErr lblk -> LedgerErr l blk`
  - `LedgerCfg lblk -> LedgerCfg l blk`
  - `AuxLedgerEvent lblk -> AuxLedgerEvent blk`
  - `Ticked lblk -> Ticked l blk`
  - `IsLedger lblk -> IsLedger l blk`
  - `ApplyBlock lblk blk -> ApplyBlock l blk`
- Index `LedgerTables`, `TxIn`, and `TxOut` by `blk` instead of by the ledger-state shape `l`. Combined with the prior eta-expansion, this collapses the duplicate `LedgerState`/`Ticked LedgerState`/`ExtLedgerState` instances into one.
  - `TxIn  :: Type -> Type`, `TxOut :: Type -> Type` — keyed by blk
  - `LedgerTables blk mk` — was LedgerTables l mk
  - `HasLedgerTables l blk` — separate l and blk parameters
  - `LedgerTablesAreTrivial l blk`, `SerializeTablesWithHint l blk` — same reshape
  - `IndexedMemPack l blk a` — was IndexedMemPack idx a
  - New `GetBlockKeySets blk` class — `getBlockKeySets` split out of `ApplyBlock`. Necessary to avoid `Proxy l` or `AllowAmbiguousTypes` as `getBlockKeySets` doesn't mention `l` anymore.
  - Removed: `MemPackIdx`, `SameUtxoTypes`, `castLedgerTables`, `TrivialLedgerTables`
  - Remove the V1 LedgerDB and the LMDB backing store. V2 is now the only LedgerDB flavor.
    - Deleted modules: `Ouroboros.Consensus.Storage.LedgerDB.V1` and all its submodules (`V1.Args`, `V1.BackingStore`, `V1.BackingStore.API`, `V1.BackingStore.Impl.InMemory`, `V1.DbChangelog`, `V1.DiffSeq`, `V1.Forker`, `V1.Lock`, `V1.Snapshots`).
    - Deleted public sublibrary `ouroboros-consensus:lmdb` (which exposed `V1.BackingStore.Impl.LMDB`, `.Bridge`, `.Status`).
    - Removed `SeqDiffMK` and the `SerializeTablesHint` type family.
    - Removed the `tryFlush` field of `LedgerDB`.
    - Removed the V1 alternatives `LedgerDbBackendArgsV1` (of `LedgerDbBackendArgs`) and `FlavorImplSpecificTraceV1` (of `FlavorImplSpecificTrace`); both types are now `newtype`s with only the V2 constructor.
    - Removed the db-analyser `--lmdb` flag and the `V1LMDB` constructor of `LedgerDBBackend`.
    - Removed the snapshot-converter `--monitor-lmdb-snapshots-in` / `--input-lmdb` / `--output-lmdb` flags and the `LMDB` constructor of `StandaloneFormat`.
  - Type changes
    - `SnapshotManager m n blk st` → `SnapshotManager m blk st` — V1 took snapshots in `ReadLocked m`, so the second monad parameter is no longer needed. `initialize`, `snapshotsMapM_`, `destroySnapshots`, and `trimSnapshots` lose the `n` parameter
  accordingly.
    - `SerializeTablesWithHint` methods (`encodeTablesWithHint` / `decodeTablesWithHint`) and their `default*` / `trivial*` helpers now take `l blk EmptyMK` directly, instead of `SerializeTablesHint l (LedgerTables blk ValuesMK)`.
    - `openDB` and `Cardano.Tools.DBAnalyser.Run.openLedgerDB` no longer require the `LedgerDbSerialiseConstraints blk` constraint.
- Change ChainDB's `addPerasVoteSync`, `addPerasVoteWithAsyncCertHandling`, `addPerasCertSync`, `addPerasCertAsync` return types to provide explicit information about the outcome of the operation.
- LSM arguments now include a second optional filepath to which, if provided,
  the LSM backend will export snapshots. This is intended to be used with the
  snapshot-converter daemon mode to read LSM snapshots without interfering with
  the running LSM Session.
- Renamed `Ouroboros.Consensus.Protocol.Praos.Views.LedgerView` to `PraosLedgerView`,
  with the fields renamed from `lv*` to `plv*`.
- Removed `PraosEnvelopeError` from the exports of `Ouroboros.Consensus.Shelley.Protocol.Praos`.
- `EnvelopeCheckError (Praos c)` and `EnvelopeCheckError (TPraos c)` are both now
  `Ouroboros.Consensus.Shelley.Protocol.EnvelopeChecks.EnvelopeError`.
- Removed modules `Ouroboros.Consensus.Protocol.Praos.Header` and
  `Ouroboros.Consensus.Protocol.Praos.VRF`. They are now provided by the `cardano-protocol` package (as `Cardano.Protocol.Praos.BlockHeader` and `Cardano.Protocol.Praos.VRF`); import from there instead.
- Change `ShelleyBasedEra` class superclass constraints:
  - change `SL.ApplyBlock era` to `SL.ApplyTick era`.
  - change `SL.GetLedgerView era` to `SL.EraForecast era`.
  - remove `NoThunks (PredicateFailure (EraRule "BBODY" era))`.
- `ShelleyCompatible proto era` has three new superclass constraints:
  - `EncCBORGroup (SL.BlockBody era)`,
  - `SL.EraBlockHeader (ShelleyProtocolHeader proto) era`,
  - `SL.ApplyBlock (ShelleyProtocolHeader proto) era`.
- Remove `ShelleyCompatible (TPraos c) BabbageEra`, `ShelleyCompatible (TPraos c) ConwayEra`,
  and `ShelleyCompatible (TPraos c) DijkstraEra` instances from `Ouroboros.Consensus.Shelley.HFEras`.
  These eras now run under Praos only.
- Remove the `ProtocolHeaderSupportsLedger` class from `Ouroboros.Consensus.Shelley.Protocol.Abstract`.
- `LedgerSupportsProtocol (ShelleyBlock (TPraos crypto) era)` instance now requires `SL.ShelleyEraForecast era`.
- `LedgerSupportsProtocol (ShelleyBlock (Praos crypto) era)` instance no longer requires
  `ShelleyCompatible (TPraos crypto) era` and instead requires `SL.EraForecast era`.
- `protocolInfoCardano`, `protocolInfoShelley` and `protocolInfoTPraosShelleyBased`
  now take an additional initial argument `SomeHasFS m` and returns
  inside `m`. Their callback for creating blocks also returns values in `m`.
- The constraint on the following functions tightens from `Applicative m` to `Monad m`:
  - `Ouroboros.Consensus.Storage.ImmutableDB.Impl.defaultArgs`
  - `Ouroboros.Consensus.Storage.LedgerDB.Args.defaultArgs`
  - `Ouroboros.Consensus.Storage.VolatileDB.Impl.defaultArgs`
  - `Ouroboros.Consensus.Storage.PerasCertDB.Impl.defaultArgs`
  - `Ouroboros.Consensus.Storage.PerasVoteDB.Impl.defaultArgs`
  - `Ouroboros.Consensus.Storage.ChainDB.Impl.Args.updateTracer`
  - `Ouroboros.Consensus.Storage.ChainDB.Impl.fromChainDbEnv`
  - `Ouroboros.Consensus.Util.Enclose.encloseWith`
  - `Ouroboros.Consensus.Storage.LedgerDB.decorateReplayTracerWithGoal`
  - `Ouroboros.Consensus.Storage.LedgerDB.decorateReplayTracerWithStart`
- `Ouroboros.Consensus.Network.NodeToClient.showTracers`,
  `Ouroboros.Consensus.Network.NodeToNode.showTracers`, and
  `Ouroboros.Consensus.Node.Tracers.showTracers` now require `Monad m`.
- Remove the `NoThunks FsPath` orphan instance from `Ouroboros.Consensus.Util.Orphans`;
  it is now provided upstream by `cardano-ledger` (`Cardano.Ledger.Orphans` in
  `cardano-ledger-core`).
- Remove the orphan `Measure ()` instance from
  `Ouroboros.Consensus.Ledger.SupportsMempool`.
- `HasBLSContext` instances for `SIGN` and `VRF` now use `minSigPoPDST` as their base context.
- Upgrade lower bounds for Node 11.1 integration of upstream packages `cardano-base`,
  `cardano-ledger`, `kes-agent`, `ouroboros-network`, `validation`
- Removed `lgrStartSnapshot` from `LedgerDB.LedgerDbArgs`. It was only ever set to
  `Nothing` and was meant for db-analyser, which now selects its starting snapshot
  via the replay goal instead. `initialize` no longer takes a `Maybe DiskSnapshot`.
- Refactored `ConvertRawHash` type class:
  + Introduced `HashSize :: Nat` associated type.
  + Changed `fromRawHash` and `fromShortRawHash` methods to enforce announced size, returning `Maybe` upon failure.
  + Introduced `unsafeFromRawHash` and `unsafeFromShortRawHash` for backwards compatibility.
- Define the default snapshot policy to be Mithril's snapshot policy.
- Delete `OverrideOrDefault` and `provideDefault`.

### Non-Breaking

- Update `Test.ThreadNet.Network` in `unstable-diffusion-testlib` accordingly to the changes made in `Ouroboros.Consensus.Network.NodeToNode`
- add `cdbSnapshotDelayRNG` field to `ChainDbEnv`.
- add `cdbsSnapshotDelayRNG` to `ChainDbSpecificArgs`.
- add `onDiskSnapshotDelayRange` to `SnapshotPolicy`.
- add LedgerDB snapshot delay trace events: `SnapshotRequestDelayed` and `SnapshotRequestCompleted`.
- Implemented generic voting committee interface.
- Implemented pure weighted Fait-Accompli logic.
- Implemented local sortition check for non-persistent seats.
- Implemented wFA^LS voting committee instance.
- Implemented EveryoneVotes voting committee instance.
- Implemented BLS-based crypto helpers to instantiate voting committee implementations.
- `PerasVoteDB` API: expose exceptions that can be thrown by the VoteDB when a vote is added (instead of exporting them from the `Impl.hs` file)
- `ChainDB` helpers: add `addPerasVoteSync`
- `ChainDB` `Background` module: add `garbageCollectPeras`
- `ObjectPoolWriter` instances for `Peras{Cert,Vote}DB` now check that an object is not already present in the DB before trying to validate it to save on expensive validation calls
- Improve generation strategy (more granular) for blocks in statemachine tests of the `ChainDB`
- Expose `getPerasRoundVoteStateMaxTargetedSlot` in the `Peras.Vote.Aggregation` module, for gargabe collection purposes
- Introduce `Ouroboros.Consensus.Util.Bitmap` providing `ByteString`-based compact bitmaps.
- Define `PerasBLSCrypto` scheme with support for all the voting committee superclasses.
- Define concrete `PerasVote` and `PerasCert` types using BLS signatures.
- Define `PerasVoteCompatibleWithVotingCommittee` and `PerasCertCompatibleWithVotingCommittee` type classes with conversions between concrete Peras types and their abstract voting committee counterparts.
- Instantiate `VotingCommitteeSupportsPeras` for both `WFALS` and `EveryoneVotes`.
- Add sanity checks for `SnapshotPolicyArgs` configurations. The node now validates snapshot policy settings on startup and warns about suspicious configurations such as inverted delay ranges, negative delays, disabled or excessively large rate limits, zero on-disk snapshots, and snapshot intervals that do not divide the Cardano mainnet epoch length (breaking Mithril compatibility).
- Introduce `Bytes32RealPoint` for real points with 32byte header hashes.
- Add module `Ouroboros.Consensus.Shelley.Protocol.EnvelopeChecks`; consolidates
  envelope-check logic previously inlined in `Ouroboros.Consensus.Shelley.Protocol.{Praos,TPraos}`.
- Add `forecastToPraosLedgerView` to `Ouroboros.Consensus.Protocol.Praos.Views`.
- Add `Ouroboros.Network.Tx.HasRawTxId` instances for the transaction-id type of every block:
  `ByronBlock`, `ShelleyBlock`, `HardForkBlock`, `DualBlock`, and `SimpleBlock`.
  To match, the `RunNode` class now has a `HasRawTxId (TxId (GenTx blk))` superclass.
- The Shelley ledger queries `GetFilteredDelegationsAndRewardAccounts`,
  `GetStakeDelegDeposits`, `GetFilteredVoteDelegatees` and `GetPoolDistr2` are now
  answered by the corresponding `cardano-ledger` functions
  (`queryStakePoolDelegsAndRewards`, `queryAccountsDeposits`, `queryDRepDelegatees`,
  `querySetSnapshotStakePoolDistr`) instead of being implemented in consensus. The
  query results have not changed.
- Add `mithrilSnapshotPolicyArgs`, which specifies when Mithril should take ledger state snapshots.
- Extend `implForgeCert` with assertions that verify that ordering function
  is compatible with the one used during certificates verification

### Patch

- Create mempool snapshots out of valid transactions instead of a Mempool InternalState.
- Define sensible default values for the `PerasParams` that were previously left as `error "yet undefined"`, following the guidelines given in the [Peras CIP](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0140) and [Peras design document](https://tweag.github.io/cardano-peras/peras-design.pdf).
- Updates on the LSM-trees ecosystem:
  - blockio-uring 0.1.0.3 -> 0.2.0.0
  - blockio 0.1.1.1 -> 0.2.0.0
  - lsm-trees 1.0.0.1 -> 1.1.0.0
- Update to `fs-sim 0.5.0.0`.
- Update to `QuickCheck 2.18`.

<a id='changelog-3.0.1.0'></a>
## 3.0.1.0 -- 2026-04-14

### Non-Breaking

- Add PerasMaxCertRound protocol parameter.
- Add Peras certificate inclusion rules.

### Patch

- Ignore exceptions when deleting a snapshot.
- Allow for empty UTxO tables in tables streaming (which is only relevant for Byron snapshots)
- Fix directory management in LSM-trees snapshot conversion.

<a id='changelog-3.0.0.0'></a>
## 3.0.0.0 -- 2026-04-07

### Breaking

- `reapplyTx` now doesn't compute the differences, and instead relies on `reapplyTxs` already having them cached.
- Removed `ComputeDiffs` in favor of `WhatToDoWithTxDiffs`.

### Non-Breaking

- Don't use `WithTempRegistry` in the VolatileDB open routine.

### Patch

- Transaction differences are cached the first time the transaction is validated, and re-used when revalidating the mempool on forging and syncing with the LedgerDB.

<a id='changelog-2.0.0.0'></a>
## 2.0.0.0 -- 2026-03-31

### Breaking

- ChainDB API: remove `getReadOnlyForkerAtPoint` in favor of
  `allocInRegistryReadOnlyForkerAtPoint`, `openReadOnlyForkerAtPoint` and
  `withReadOnlyForkerAtPoint`.
- LedgerDB API: remove `getForkerAtTarget` in favor of `openForkerAtTarget`
  which no longer expects a `ResourceRegistry`.
- LedgerDB initialization now runs in `WithTempRegistry st m` for tracking the
  LedgerDB resources.
- LedgerDB API: rename `mkLSMArgs` to `mkLSMArgsIO`
- `ValidateArgs`: remove `resourceReg` for a continuation `onSuccess` that will
  be run if the candidate is fully valid.
- The continuation in `localStateQueryServer` now returns a `ResourceKey` as it
  should allocate the resource in a `ResourceRegistry`.
- The Mempool no longer uses `ResourceRegistry` anywhere.

### Non-Breaking

- Bump upper bound on io-classes dependency.

### Patch

- Updated bound on `ouroboros-network` to `^>=1.1`.

<a id='changelog-1.0.0.0'></a>
## 1.0.0.0 -- 2026-03-16

### Breaking

- Added `txWireSize` method to `TxLimits` class to provide
  a CBOR-encoded transaction size as it is when transmitted
  over the network.

- Implement `txWireSize` of `TxLimits` instantiations for Byron and Shelley
- New `ShelleyNodeToClientVersion15`, which support retrieving all (not only big) ledger peers by `GetLedgerPeerSnapshot`.
- New `CardanoNodeToClientVersion19` which maps to `ShelleyNodeToClientVersion15`.

- Added `txLogicTracer` and `txCountersTrace` to `Tracers'`.
- Added `rnTxSubmissionLogicVersion` and `rnTxSubmissionInitDelay` fields to `RunNodeArgs`.
- Added new `getTxChannelsVar`, `getSharedTxStateVar` and `getTxMempoolSem` fields to `NodeKernel`.

- Implement LSM-trees backend for LedgerDB V2 handles.
- Define new `LedgerDbBackendArgs` that will be provided by the node.
- Drop `Eq (Ouroboros.Consensus.Storage.ChainDb.Impl.Types.TraceEvent blk)` instance.
- Delete unused `Ouroboros.Consensus.Storage.LedgerDB.V1.Args.defaultLedgerDbFlavorArgs`.
- LedgerDB V2 forker reading functions now also receive a LedgerState to deserialize values from LSM trees.
- Expose `indexedPackByteArray` and define new `indexedUnpack` mirroring `unpack` from the `mempack` package.

- `srnLdbFlavorArgs` was renamed to `srnLedgerDbBackendArgs` and changed its type to `LedgerDBBackendArgs`.

- Add modules `Ouroboros.Consensus.Storage.PerasCertDB{,.API,.Impl}`, notably defining the types`PerasCertDB`, `PerasCertSnapshot` (read-only snapshot of certs contained in the DB), and `AddPerasCertResult`; alongside their respective methods
- Add modules `Test.Ouroboros.Storage.PerasCertDB{,.StateMachine,.Model}` for q-s-m testing of the `PerasCertDB` datatype. The corresponding tests are included in the test suite defined by `Test.Ouroboros.Storage`

- Make the `ChainDB` aware of the `PerasCertDB`, and modify the chain selection function accordingly. In practice, it means that the candidate fragment is now selected based on its Peras weight, instead of its length.

  Note that if Peras is disabled (which is the default), there is no observable difference.

- Add module `Ouroboros.Consensus.Peras.SelectView`, which introduces a `WeightedSelectView` to correctly measure the length of a chain fragment.

- Change HFC types so that:
  - `EraParams` now records an optional Peras round length.
  - `Bound` now records an optional Peras round number.
  - `Serialize` instances for `EraParams` and `Bound` now account for these
    optional parameters in a backwards-compatible manner.
- Add two new top-level queries:
    ```haskell
    perasRoundNoToSlot :: PerasRoundNo -> Qry SlotNo
    slotToPerasRoundNo :: SlotNo -> Qry PerasRoundNo
    ```
- Add round-trip test between `perasRoundNoToSlot` and `slotToPerasRoundNo`.
- Add Peras-specific test for `perasRoundNoToSlot`.

- In module `Ouroboros.Consensus.Node.GSM`, `GSMView` now has a monadic `getCandidateOverSelection :: STM m (selection -> chainSyncState -> CandidateVersusSelection)` instead of the previous pure `candidateOverSelection`. This is due to the fact that chain comparisons now depend on the set of Peras certificates (if Peras is enabled).

- Add `eraPerasRoundLength` parameters to `{Byron,Shelley}EraParams` structs.

- Flip serialization of `TxIx` in Mempack, to ensure lexicographic order on the
  serialized form matches the Haskell Ord, allowing for incremental streaming of
  values among backends. Note this happens at the same time as the versioning of
  the LedgerTables codec which will induce a replay of the chain.

- Version ledger tables encoding. Define `TablesCodecVersion1`.
- InMemory snapshots used to store the tables in `<snap>/tables/tvar`. Now they
  store the tables in `<snap>/tables`.

- Extracted `Ouroboros.Consensus.Storage.LedgerDB.V2.LSM` into a separate sub-library `ouroboros-consensus-lsm`.
- Extracted `Ouroboros.Consensus.Storage.LedgerDB.V1.BackingStore.Impl.LMDB*` into a separate sub-library `ouroboros-consensus-lmdb`.
- Define `Ouroboros.Consensus.Storage.LedgerDB.V2.Backend.Backend` class that allow for interaction with backends mainly opening them, and define instances for all existing V2 backends.
- Define `Ouroboros.Consensus.Storage.LedgerDB.V1.BackingStore.Backend` class that allow for interaction with backends mainly opening them, and define instances for all existing V1 backends.
- Define `Ouroboros.Consensus.Storage.LedgerDB.APIStreamingBackend` class that allows for streaming in/out from a backend, and define instances for all existing backends.
- Delete `LedgerDbFlavorArgs`. Repurpose `LedgerDbBackendArgs` for the arguments needed by the `Backend` classes to initialize a backend, and expect it in `LedgerDbArgs`.
- Delete `V1.FlavorImplSpecificTrace` and `V2.FlavorImplSpecificTrace` and use `Backend(SomeBackendTrace)` for those.

- Expect `srnLedgerDbBackendArgs :: LedgerDbBackendArgs m blk` as an argument, type which changed semantics in the abstract layer.

- `Ouroboros.Consensus.Storage.LedgerDB.(V1.BackingStore|V2).Backend(Trace)` no longer depends on the running monad `m`.

- Legacy snapshots will be rejected and deleted, instead of crashing consensus.

- Add `rnFeatureFlags` field to `RunNodeArgs` to store enabled experimental feature flags.

- Allow `cardano-node` to integrate `kes-agent`: make the `PraosCredentialsAgent` constructor of `PraosCredentialsSource` usable by removing `Void`.

- Change V2 LedgerDB trace types to include enclosing times.

- Store previous epoch nonce in PraosState and adapt its serialization format.

- ChainDB API: add a new function `waitForImmutableBlock`.
- ImmutableDB API: add a new function `getBlockAtOrAfterPoint_`.

- LSM-trees backend is now able to track the size of the tables. This is exposed
  via `tablesSize`, which changed from `Maybe Int` to `Int`.

- Add `ReasonForSwitch` to `ChainOrder` class, modify `preferCandidate` to
  return `ShouldSwitch (ReasonForSwitch tv)`.
- Implement reasons for switching for `SelectView`
  (`SelectViewReasonForSwitch`: length or tiebreak), `WeightedSelectView`
  (`WeightedSelectViewReasonForSwitch`: weight or tiebreak), `WithEmptyFragment`
  (`WithEmptyFragmentReasonForSwitch`: empty or not, or tiebreak).
- Modify `AddedToCurrentChain` and `SwitchedToAFork` traces to include the
  reason for switching.
- Chain selection now carries the potential reasons for switching, and
  eventually emits the reason for performing the switch in `AddedToCurrentChain`
  or `SwitchedToAFork` traces.

- Added `mkMempoolPredicateFailure` method to `LedgerSupportsMempool`.
- Added `ExnMempoolTimeout` exception to Mempool.
- Added `addTestTx` field to Mempool `API` record type, for testing only.
- Added `MempoolTimeoutConfig`, `DiffTimeMeasure`, `TxMeasureWithDiffTime` types.
- Added the `DiffTimeMeasure` component alongside the `TxMeasure` that the
  Mempool's finger-tree maintains, measuring how much monotonic clock each tx
  took to validate.
- Enriched argument of `snapshotTake` method in the `MempoolSnapshot` record
  type. You can pass `InfiniteDiffTimeMeasure` if you don't care about limiting
  the new dimension.
- Added `Maybe MempoolTimeoutConfig` argument to `openMempool`. Passing
  `Nothing` disables the timeout.

- Added `rnMempoolTimeoutConfig` argument to `RunNodeArgs`.
- Added `TxMeasureWithDiffTime` argument to the `TraceForgedBlock` event.

- Remove unused `blk` type variable in Forkers and related types.

- Add `MempoolRejectionDetails` to `TraceMempoolRejectedTx` (so defensive
  mempool rejections are easy to spot and `CountM` downstream).

- Adapt Praos' Common definitions for returning `ShouldSwitch` in Chain selection.
- Define reasons why a Praos Chain selection would switch to a fork (`PraosReasonForSwitch`).

- Adapt to the fact that block decoders may fail, i.e. change the block annotated decoder types from `Lazy.ByteString -> ShelleyBlock proto era` to `Lazy.ByteString -> Either Plain.DecoderError (ShelleyBlock proto era)`. Very importantly, while `Header` decoding still cannot fail, it has to use the same low-level decoding functions from the Ledger and Networking layers; hence, we have to introduce an `error` call into the `decodeShelleyHeader` to account for an impossible case of `Header` decoding failing and make types match. We aim to remove this error call as soon as possible.
- Introduce transaction levels, adapting to the nested transactions feature in Ledger. Every occurrence of Ledger's `SL.Tx` becomes `SL.Tx SL.TopTx`.
- The serialisation of `ApplyTxError` changes in `NodeToClientV_16`-`NodeToClientV_23` for all eras except Conway (the current era at the moment). This is due to changes in the `ApplyTxError` type in Ledger. This should not impact users submitting transactions in the current era (Conway) which is the expected use case.
- The on-disk serialisation of `LedgerState` and `ExtLedgerState` changed due to the changed in Ledger. This requires a chain replay.

- Rename: `mkMempoolPredicateFailure` to `mkMempoolApplyTxErr`, `mkMkMempoolShelleyPredicateFailure` to `mkEraMkMempoolApplyTxError`.

- Removed unused `Ord` instance for `DiskSnapshot`

- Add `LedgerSupportsPeras` constraint to `SingleEraBlock`.
- Update serialization of Shelley ledger state to encode/decode the new field.

- Add module `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.API` defining `ObjectPool{Reader,Writer}` interfaces, through which ObjectDiffusion will access/store the objects to send/that have been received.
- Add module `Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.PerasCert` containing implementation of `ObjectPool` interfaces for `PerasCert(DB)`.

- Cleanup Chain selection:
  - Removed `Ouroboros.Consensus.Fragment.Validated` as it was only an
    indirection over `Ouroboros.Consensus.Fragment.ValidatedDiff`.
  - Initial chain selection now also performs the commit on the forker and
    returns only the selected fragment of headers.
  - Deleted `ChainAndLedger` as it was an unnecessary indirection.
  - Deleted `validateCandidate` as it was an unnecessary indirection to
    `ledgerValidateCandidate` which was now renamed to `validatedCandidate`.
- Cleanup LedgerDB:
  - `validateFork` allows for `l` other than `ExtLedgerState`.
  - `validateFork` expects a non-empty list of headers.
  - `ValidateArgs` now expects an `l` that can be different to `ExtLedgerState`.
  - `Ap` has been simplified to monomorphize the constraints. `applyBlock` and
    related functions now run on an appropriate monad.
  - Classes `ThrowsLedgerErrors` and `ResolvesBlocks` have been deletes as
    unnecessary.
  - `MonadBase` scattered constraints have been removed as unnecessary.
  - `AnnLedgerError` carries a point to the latest valid block instead of a
    forker.

- Updated to `typed-protocols-1.2`, which requires the introduction of a bunch of `NFData` constraints.
- Updated to `cardano-crypto-class-2.3`
- Remove the implementation of the `GetStakeSnapshots` ledger query, which is now imported from `cardano-ledger`. The result type, `SnapShots`, was moved to Ledger as well.
- Update to `random-1.3.1`.

- Absorbed `ouroboros-consensus-lsm` into `ouroboros-consensus:lsm`.
- Absorbed `ouroboros-consensus-lmdb` into `ouroboros-consensus:lmdb`.
- Absorbed `ouroboros-consensus-protocol` into `ouroboros-consensus:protocol`.
- Absorbed `ouroboros-consensus-diffusion` into `ouroboros-consensus:diffusion`.
- Absorbed `ouroboros-consensus-cardano` into `ouroboros-consensus:cardano`.

- Use `RawBlockHash` in `LedgerPeersConsensusInterface` and `GetLedgerPeerSnapshot` query.
- Update N2C part of `latestReleasedNodeVersion` to `NodeToClientV_23`.

### Non-Breaking

- new `GetLedgerPeerSnapshot'` query, for which a backwards-compatible pattern is provided.

- Provide `txWireSize` to TxSubmission protocol

- Small refactoring inside doValidateKESSignature to make it more readable.

- Update code using `EraParams` now that it has a new field `eraPerasRoundLength` for Byron and Shelley eras.

- `EraSummary` is now indirectly Peras-aware via `EraParams`:
  - In a valid summary, Peras round length must divide the epoch size.

- Committing a forker will move the handles to the registry of the LedgerDB. The
  discarded fork will be queued to be released by the `garbageCollect` logic.

- Expose `Ouroboros.Consensus.Storage.LedgerDB.(V1.BackingStore|V2).Backend(Trace)` constructors.

- Allow generating k>2 in ChainDB state machine tests on the fly.
- Improve chances of switching to a shorter chain in ChainDB state machine tests.

- Introduce `Ouroboros.Consensus.Peras.Params` module.
- Introduce `WithArrivalTime` combinator.
- Refactor `HasPerasCertX` field projection typeclasses.
- Add `getLatestCertSeen` method to the PerasCertDB API.

- Add plumbing to provide a SystemTime to the PerasCertDB to record certificate
  arrival times.

- Define Peras votes and their corresponding certificate forging API.

- Add explainable boolean predicate DSL and evaluator.
- Add pure Peras voting rules and mocked up conformance tests.

- Optimize Block Header hash computation and as a result also remove redundant `Crypto` constraint on the `headerHash` function.
- Add `HashAnnotated` instance for `Header`
- Add `MemoHashIndex` type family instance for `HeaderRaw`

- Add Peras vote aggregation logic.
- Add PerasVoteDB API and in-memory implementation.
- Add ObjectDiffusion instances for Peras votes using the PerasVotedDB as backend.

- Add instances for `ReasonForSwitchByTiebreaker` for Praos and TPraos.

- Update to `kes-agent-1.2` and `kes-agent-crypto-1.1`

- The serialisation of `LedgerConfig` has changed in `NodeToClientV_23`.

- Add new `QueryDRepsDelegations` query.

- Add `getPerasCertInBlock` method to `BlockSupportsPeras` typeclass.
- Extend Shelley ledger state to keep track of the latest Peras certificate round number seen on chain.
- Add `LedgerSupportsPeras` typeclass.
- Add instance `LedgerSupportsPeras` for the extended Shelley ledger state.
- Add instance `LedgerSupportsPeras` for `HardForkBlock`.
- Add trivial empty `LedgerSupportsPeras` for other blocks that do not support Peras.
- Add `getLatestPerasCertOnChainRound` method to `ChainDB` API.

- Add `FromCBOR` and `ToCBOR` instances for `OneEraHash`

- Added a complete set of pattern synonyms for `EraIndex (CardanoEras c)` in
  `Ouroboros.Consensus.Cardano.Block` in the `ouroboros-consensus:cardano`
  library.

### Patch

- Added size limits for keep-alive server
- Addes size limits for peer-sharing client & server

- Bump `cardano-ledger-core` dependency to 1.19.

- Bump ledger dependencies:
  - `cardano-ledger-allegra` 1.8 → 1.9
  - `cardano-ledger-alonzo` 1.14 → 1.15
  - `cardano-ledger-api` 1.12 → 1.13
  - `cardano-ledger-conway` 1.20 → 1.21
  - `cardano-ledger-core` 1.18 → 1.19
  - `cardano-ledger-dijkstra` 0.1 → 0.2

- Ensure the initial handle allocated by opening a forker is deallocated in all
  situations.

- Bump to `resource-registry ^>= 0.2`.

- LSM-trees database directory is now created on startup.

- Ensure the `LedgerDbArgs` are garbage collected once we start the LedgerDB.
- Ensure the `ProtocolInfo` is garbage collected once we start Consensus.

- Ensure the `ProtocolInfo` is garbage collected once we start Consensus.

- Fix a race condition between chain switches and LedgerDB.V1 forker acquisition.

- Ensure Mempool always deallocates stale forkers, or rather that it does not
  try to allocate a new one unless completely necessary and closes the old one
  in the process.

- The Mempool sync thread was allocated in the top level registry in order to
  ensure it would be cancelled before the mempool registry was shutting
  down. This was solved in `resource-registry-0.2.0.0`.

- Fix double read lock acquisition when opening a forker in LedgerDB V1.
- Ensure the read lock acquired when opening a forker is released in the presence of exceptions.
- Ensure the forker is tracked in the resource registry from the start and it will only deallocate the read lock once.

- Make forker tracers more informative, with enclosing times.

- Fix leaky read lock acquisition that could lead to whole node deadlock.

- Force snapshot tracer to avoid retaining the Genesis state.

- Emit eventlog markers on snapshot and genesis loading.

- Avoid retention of intermediate closures in LSM-trees LedgerDB handles.
- Keep track of resources to release in InMemory LedgerDB handles.
- Ensure initial LedgerState is not retained when replaying the chain.

- Integrating upstream Breaking changes for the Mempool timeout.

- Adapt to `preferAnchoredCandidate` returning `ShouldSwitch` instead of `Bool`.

- Bump `cardano-protocol-tpraos` to 1.5.

- Downgrade hard mempool timeouts to soft timeouts for local clients.

- Do not delete snapshots if they are permanent even if they are from the
  future.

- Permanent (suffixed) snapshots at genesis will not be deleted but they won't
  be used either.

- Fix leaked handles on uncommitted forkers in V2 LedgerDB.


# Archeological note

Before joining all packages into one, the changelogs were kept in separate files for each package:

- [ouroboros-consensus/CHANGELOG.md](./ouroboros-consensus/CHANGELOG.md)
- [ouroboros-consensus-diffusion/CHANGELOG.md](./ouroboros-consensus-diffusion/CHANGELOG.md)
- [ouroboros-consensus-cardano/CHANGELOG.md](./ouroboros-consensus-cardano/CHANGELOG.md)
- [ouroboros-consensus-protocol/CHANGELOG.md](./ouroboros-consensus-protocol/CHANGELOG.md)
