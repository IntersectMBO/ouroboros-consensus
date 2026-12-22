# Ouroboros-consensus Changelog

The changelog is organized by the main four libraries: Core, Protocol, Diffusion
and Cardano. Each library has their own Patch, Non-Breaking and Breaking
sections.

# Changelog entries

<a id='changelog-6.1.0.0'></a>
## 6.1.0.0 -- 2026-12-23

### Breaking

- Remove `unpackEither` for `Data.MemPack.unpack`.
- Rename `indexedUnpackEither` to `indexedUnpack`, following `mempack` API.

- `Backend.mkResources` takes the number of snapshots the LedgerDB keeps on
  disk (`NumOfDiskSnapshots`).
- New LSM backend trace `LSMManyExportedSnapshots`, a warning emitted after
  exporting a snapshot when the export directory holds at least twice
  `NumOfDiskSnapshots` entries. Exported snapshots are never deleted by the
  node, so operators should remove those they no longer need. It is traced at
  `Warning` severity under the `...BackendTrace.LSM.LSMManyExportedSnapshots`
  namespace; the severity of the LedgerDB V2 backend traces is now decided by
  each backend's `MetaTrace` instance rather than fixed to `Debug`.

- `ProtocolCardano` includes the Dijkstra era.

### Non-Breaking

- Mark `NodeToNodeV_16` and `NodeToClientV_24` as the latest released versions
  of `CardanoBlock`, so a node offers them without experimental protocols.
  - Node-to-node connections on `NodeToNodeV_16` run the `LeiosNotify` and
    `LeiosFetch` mini-protocols and the V2 tx-submission outbound side.
  - Clients on `NodeToClientV_24` can use the `GetStakePoolState` and
    `GetLeiosCommittee` queries.
  - The experimental `NodeToNodeV_16` of `ouroboros-consensus` 4.x and 5.x is
    incompatible, as it carried the Peras flag that moved to `NodeToNodeV_17`.

- Build against `cardano-config` 5, which makes the Dijkstra genesis mandatory.

- Build against `cardano-ledger-core` 1.25 and extract Peras voting keys from
  the ledger's `BlsKeyState` wrapper.

- db-analyser and db-synthesizer validate and forge up to protocol version 12
  whether or not `ExperimentalHardForksEnabled` is set, as cardano-node does.

### Patch

- `diff` takes a value that is the same object before and after as unchanged,
  without comparing it.

- Evaluate the block configuration before installing the ImmutableDB
  completeness check, so the check does not retain the ChainDB arguments and
  initial genesis.

- Document that the minor version of `cardanoProtocolVersion` is the node's
  self-reported software tag of
  [CIP-0203](https://cips.cardano.org/cip/CIP-0203), which every forged header
  carries unchanged.

- Bump Mempack to 0.2.2.1.

- Bump snapshot encoding version to trigger a replay in node 12.0.

- When the LSM backend is given an export path, export each snapshot `N` into
  `<export path>/N` (where `snapshot-converter` expects it), replacing any
  directory already there. Previously every export targeted the export path
  itself, which always exists, so taking a snapshot failed with
  `SnapshotExportDirExistsError` and crashed the node (issue #2614).

- The mempool rejects a Dijkstra transaction that exceeds `mempoolTimeoutSoft`,
  as it does a Conway one, instead of adding it.

- `estimateBlockSize` counts the 4 bytes of a Dijkstra header that the Leios
  header size leaves out, so BlockFetch no longer underestimates Dijkstra
  blocks.
- `estimateBlockSize` is documented as an upper bound for canonically encoded
  blocks: non-minimal CBOR length prefixes can make a block a few bytes larger.

<a id='changelog-6.0.0.0'></a>
## 6.0.0.0 -- 2026-12-18

### Breaking

- The Dijkstra era runs a new protocol, `Praos2` (in the new module
  `Ouroboros.Consensus.Protocol.Praos2`): Praos with the Leios overlay.
  - Every Dijkstra type in `ouroboros-consensus-cardano` changes from
    `ShelleyBlock (Praos c) DijkstraEra` to `ShelleyBlock (Praos2 c) DijkstraEra`.
    `CardanoHardForkConstraints` additionally requires the new `LeiosCrypto c`.
  - Dijkstra headers are the Leios block header from `cardano-protocol`, which
    adds whether the block body carries a Leios certificate and an optional
    endorser block announcement. This changes the wire format of Dijkstra
    headers and blocks, and the on-disk encoding of the Dijkstra
    `ChainDepState`. The `LeiosEraBlockHeader` instance and
    `ShelleyCompatible (Praos c) DijkstraEra` are removed.
  - An endorser block may not be certified across an era or epoch boundary.
    Header validation fails with the new `LeiosEbTooBig`,
    `LeiosCertWithoutAnnouncement` and `LeiosCertTooYoung`.
  - `ProtocolHeaderSupportsEnvelope` gains `pHeaderContainsLeiosCert`,
    `ShelleyBasedEra` gains `getLeiosEraDict`, and `ShelleyCompatible` gains
    `protocolLeiosEraDict`.
  - `ProtocolHeaderSupportsKES.mkHeader` takes a proxy for the era of the block
    being forged, and the Leios fields of the header as a
    `WhenLeios proto (Bool, StrictMaybe EbReferencesAnnouncement)`.
    `forgeShelleyBlock` additionally requires `Applicative (WhenLeios proto)`
    and `Foldable (WhenLeios proto)`.
  - `TranslateProto` gains a third parameter, the ledger era being translated
    into, and `translateLedgerView` takes the `TranslationContext` of that era.
    The degenerate `TranslateProto p p era` instance is removed.

- The Praos implementation moved to the new module
  `Ouroboros.Consensus.Protocol.PolyPraos`, where the types are indexed by the
  protocol so that `Praos` and `Praos2` share them.
  `Ouroboros.Consensus.Protocol.Praos` re-exports what it used to define.
  - `PraosState c` is a synonym for `PolyPraosState (Praos c)`, which gains the
    `praosStateLeiosAnnouncement` field.
  - `PraosValidationErr c` is a synonym for `PolyPraosValidationErr (Praos c) c`.
  - `HeaderView crypto` becomes `PolyPraosValidateView proto crypto`, which
    gains the `hvLeios` field and signs `Signed (ShelleyProtocolHeader proto)`
    instead of the Praos `HeaderBody`. `PraosValidateView c` names it for
    `Praos`.
  - `PraosLedgerView` becomes `PolyPraosLedgerView proto`, with the Leios part
    of the ledger view in `plvLeios` (a `LeiosLedgerView`) and the Peras one in
    `plvPeras`. `PraosLedgerView c` names it for `Praos`.
    `forecastToPraosLedgerView` is replaced by the method
    `forecastToPolyPraosLedgerView` of the new class
    `ForecastToPolyPraosLedgerView`.
  - `CanBeLeader` of `Praos c` and `Praos2 c` is `PolyPraosCanBeLeader`: the
    Praos credentials and, with Leios, the BLS keys. `ShelleyLeaderCredentials`
    gains `shelleyLeaderCredentialsBLSKeys`.
  - `praosCheckCanForge` takes the `PraosParams` instead of the whole
    `ConsensusConfig (Praos c)`.
  - The new data family `LeiosOnly proto a b` gates the Leios fields and error
    constructors of the shared types: `WhenLeios proto` is a field only the
    protocols with Leios fill, and `VoidUnlessLeios proto` a constructor only
    they can build. `PerasOnly`, `WhenPeras` and `VoidUnlessPeras` do the same
    for Peras.

- Blocks and their protocols describe Leios to the rest of consensus.
  - `BlockSupportsProtocol` and `ShelleyProtocol` require the new class
    `LeiosProtocol` for the block protocol, in
    `Ouroboros.Consensus.Leios.Protocol`, with the methods
    `getLeiosAnnouncement`, `getContainsLeiosCert`,
    `getCertifiableLeiosAnnouncement`, `leiosAnnouncementToCertify`,
    `getLeiosKeys`, `validateLeiosAnnouncement` and `getLeiosLedgerView`.
  - `SingleEraBlock` and `RunNode` require the new class `BlockSupportsLeios`,
    with the methods `blockLeiosCert`, `validateEndorserBlock`,
    `ledgerAnnouncedLeiosPoint`, `applyEndorserBlock`, `blockTxsTotals` and
    `inlineEndorserBlockTxs`.
  - `LedgerSupportsProtocol` gains `ledgerViewAtTip`, the ledger view at the
    tip slot of an unticked ledger state.
  - `ExtValidationError` gains `ExtValidationErrorLeiosCert`, for a block with
    an invalid Leios certificate.
  - `RunNode` requires `PerasProtocol` for the block protocol and
    `ShowProxy (LocalTxMonitorTx blk)`.

- Ledger state snapshots are written with snapshot encoding version 2, and that
  is the only version the snapshot decoder accepts. Snapshots written by earlier
  versions, including the pre-versioned format, cannot be read and have to be
  regenerated.
  - The inner version numbers of the snapshot contents are gone: `PBftState`,
    `TPraosState`, `PolyPraosState` and the Shelley ledger state are no longer
    wrapped in `encodeVersion`.
  - The `WithOrigin` tip of the Byron ledger state and the last slot of
    `PolyPraosState` are encoded with `encodeWithOrigin` (`[]` / `[x]`).
  - The result of the `DebugChainDepState` query uses the same encoding as the
    chain-dependent state in a snapshot, so it changes too.
  - `decodeLBackwardsCompatible` was renamed to `decodeL` and only takes the
    ledger decoder. `readExtLedgerState` no longer takes a header hash decoder.

- Integrated a new `cardano-ledger` and `cardano-base`:
  - The on-disk encoding of the ledger state changes in every Shelley-based era.
  - A Shelley-based `GenTx` holds a `MempoolTx` from cardano-ledger, and the
    codec uses the mempool transaction format. In Dijkstra that format omits
    the `is_valid` flag, so tx-submission no longer sends it. `mkShelleyTx` and
    `applyShelleyBasedTx` take a `MempoolTx`.
  - `Ouroboros.Consensus.Shelley.Ledger.Query.NonMyopicMemberRewards` was
    replaced with `QueryResultNonMyopicMemberRewards` from
    `cardano-ledger-api:Cardano.Ledger.Api.State.Query`.
  - The Peras committee functions `createProofOfPossession` and
    `verifyProofOfPossession` use the proof of possession from cardano-base and
    no longer take a stake pool `KeyHash`.

- Endorser blocks in `Ouroboros.Consensus.Leios.Types` use the types, encoding
  and hashes of cardano-ledger.
  - `EndorserBlockHash` and `RankingBlockHash` replace `EbHash` and `RbHash`,
    and `TxHash` is the full transaction hash, as in the ledger, not the hash of
    the body only. `RankingBlockHash` is a newtype whose
    `SignableRepresentation` is the bytes of the hash, which votes sign;
    `toRankingBlockHash` converts a `HeaderHash`.
  - `EndorserBlock`, a newtype over `EbReferences` from cardano-ledger, replaces
    `LeiosEb` and keeps the bytes it arrived in. Build one with
    `mkEndorserBlock`. `deserialiseEndorserBlock` takes a proxy of the era and a
    `Serialised EndorserBlock`, and `serialiseEndorserBlock` returns a
    `Serialised EndorserBlock`.
  - The endorser block functions drop their `Leios` prefix:
    `encodeEndorserBlock`, `encodeEndorserBlockSize`, `endorserBlockReferences`
    and `referencesCapacity`. `encodeLeiosEbItemSize` is now
    `sizeEndorserBlockReference`. `leiosEbBodyItems` and
    `encodeLeiosEbMaxFramingSize` are gone.
  - The `SignableRepresentation LeiosPoint` instance is removed: votes sign the
    `RankingBlockHash` of the announcing ranking block.

- The ChainDB keeps the certified endorser blocks, checks the certificates,
  and applies each endorser block before the block that certifies it. A block
  with an invalid certificate is invalid, and a block whose endorser block the
  LeiosDB lacks is parked until the LeiosDB has it
  (`ReconsideredParkedBlocks`).
  - `ChainDbSpecificArgs` gains `cdbsLeiosDb` (no default),
    `cdbsSubscribeLeiosAcquisitions` and `cdbsOnNewLeiosValidClaim`.
    `completeChainDbArgs` takes them after the backend arguments of the
    LedgerDB and requires `BlockSupportsProtocol blk`;
    `Ouroboros.Consensus.Node.openChainDB` takes the LeiosDB, the
    `LeiosAcquisitions` and the function recording a new valid claim.
  - `addBlockAsync`, `addBlock`, `addBlock_` and `addBlockWaitWrittenToDisk`
    take a `CertRbInfo` for a block containing a certificate, the block that
    BlockFetch matches is a `MatchedBlock` carrying it, and `addBlock` of
    `InitChainDB` is renamed `addTheFirstEbb`. `chainSelectionForBlock` takes a
    `TentativeHeaderPermission`.
  - `ImmutableDbArgs` gains `immCheckExternalCompleteness`, and the chunk
    errors gain `ChunkErrIncomplete`.
  - The VolatileDB gains `getLeiosAnnouncers` and
    `forgetLeiosCertsAtStartUpExcept`, and the VolatileDB trace
    `ForgotLeiosCertBlocks` and `ReadmittedForgottenBlock` (see
    `docs/website/contents/explanations/valid_claims_startup.md`). The
    `BlockInfo` gains `biLeios`, `VolatileDbArgs` gains `volLeiosBlockInfo`, and
    `extractBlockInfo` takes a function giving the `LeiosBlockInfo` of a block.
  - `HeaderStateWithTime` carries the Leios part of the ledger view, and
    `HeaderWithTime` the `CertRbInfo` of the block (`hwtCertRbInfo`).
    `mkHeaderWithTime` is removed: `SuccessForkerAction` receives the headers of
    the validated blocks, `ValidateSuccessful` carries them, and `validateFork`
    requires `ExtLedgerState`. `mkHeaderStateWithTimeFromSummary` takes the
    ledger config and the extended ledger state.
  - `LedgerDB.openDB`, `V2.mkInitDb`, `ValidateArgs` and `V2.reapplyThenPush`
    take a `ResolveEndorserBlock`. `ChainDbFailure` gains
    `ChainDbMissingEndorserBlock`, which shuts the node down and triggers full
    validation on the next start.
  - `TraceValidateEvent` gains `AppliedBlockTotals`. `TraceDownloadedHeader`,
    `AddedBlockToVolatileDB`, `AddedToCurrentChain` and `SwitchedToAFork` carry
    the `LeiosBlockInfo` of their blocks.
  - The LedgerDB types are monomorphized to `ExtLedgerState`: `Forker`,
    `ForkerEnv`, `SuccessForkerAction`, `ValidateArgs`, `LedgerDB`,
    `LedgerDBEnv`, `LedgerDBHandle`, `LedgerDBState`, `LedgerDbCfgF`,
    `LedgerSeq`, `TestInternals`, `StateRef`, `LedgerTablesHandle`,
    `LSMConstraints`, `StreamingBackend`, `YieldArgs`, `SinkArgs`, `Yield` and
    `Sink`. `LedgerDB'`, `TestInternals'`, `Forker'` and `LedgerSeq'` are
    deleted.
  - `embedBoundedEpochContext` drops the `All Top (HardForkIndices blk)`
    constraint.

- Forging builds endorser blocks and certifying blocks, and prepares blocks
  ahead of their slot.
  - `forgeBlock` and `forgeShelleyBlock` return the new record
    `ForgeBlockResult`: the forged `rankingBlock`, and the `endorserBlock` it
    announces, if any.
  - `ForgeBlockArgs` gains `fbEbTxs`, the transactions of the endorser block,
    and `fbLeiosCert`, the certificate of the endorser block that the
    predecessor announced, if the block certifies it. The body of a certifying
    block carries no transactions, but the block may announce an endorser block.
  - `TxLimits` has the new superclass `TxEbMeasureByteSize (TxEbMeasure blk)`,
    and `CanHardFork` has `TxEbMeasureByteSize (HardForkTxEbMeasure xs)`.
  - `Ouroboros.Consensus.NodeKernel.Forge.forge` no longer checks leadership.
    It takes three new arguments:
    - the proof that the node leads the slot, from the new `firstLeadingSlot`;
    - the block prepared for the slot by the new `prepareBlock`, if any;
    - a callback for each forged endorser block.
  - `preparedForgingLeadSlots` of `NodeKernelArgs` and
    `rnPreparedForgingLeadSlots` of `RunNodeArgs` say how many slots ahead the
    node prepares blocks (`PreparationLeadSlots`, none or one). Only a prepared
    block certifies or announces an endorser block.
  - `TraceForgeEvent` gains `TraceStartPreparing`, `TracePreparedTxs`,
    `TraceStartForgePrepared`, `TraceStartForgeUnprepared`, `TraceCertifying`,
    `TraceNotCertifiable`, `TraceNoLeiosCert`, `TraceNoEndorserBlock`,
    `TraceEndorserBlockNotApplicable`, `TraceEndorserBlockCutShort` and
    `TraceForgedEndorserBlock`, and drops `TraceBlockContext`,
    `TraceLedgerView` and `TraceNoLedgerView`.
  - `TraceForgedBlock` carries the hash of the endorser block the block
    certifies, if any, and the `TxMeasure` of the block instead of the mempool
    size.
  - `TraceStartLeadershipCheck` carries the current slot, shown as
    `currentSlot`. The leadership traces of a slot come when the node prepares
    the slot, which is also when the KES key evolves.

- The mempool fills a ranking block and an endorser block within a time limit.
  - `getSnapshotFor` takes the capacities of a ranking block and an endorser
    block, and a time limit, and returns `TransactionsToForge`: the
    transactions of each block with their measure, and whether the time limit
    cut it short.
  - `TraceEventMempool` gains `TraceGetSnapshotFor`.
  - `snapshotPartition` is replaced by `snapshotPartitionWithInitialPayload`,
    which reserves room for an optional Peras certificate.
  - `revalidateTxsFor` and `revalidateTxsFor'` take a function to read ledger
    tables instead of a `ReadOnlyForker`. `computeSnapshot` and
    `snapshotFromValidTxs` are removed; build snapshots with `snapshotFromIS` or
    the new `snapshotFromTxSeq`.
  - `MempoolEnv` holds the mempool state in a `StrictSVar` (`mpEnvStateVar`),
    so reading the mempool no longer blocks while a writer holds the lock.
  - `LedgerSupportsMempool` gains `txLeiosMemoizedHashAndBytes` and
    `tickedLedgerMajorProtocolVersionWord16`. The `Mempool` gains
    `getLeiosTxIndex`.
  - `HasTxs`, `extractTxs` and `countByronGenTxs` move to the testlibs:
    `Test.Util.BlockTxs` in `unstable-consensus-testlib` has them as
    `HasBlockTxs`.

- `LocalTxMonitor` serves the mempool's transactions as the new data family
  `LocalTxMonitorTx`, instead of `GenTx`. Through Conway it has the same bytes
  as before. From Dijkstra on it is `Tx TopTx` from cardano-ledger, which keeps
  the `is_valid` flag, so a client can tell phase-2 invalid transactions apart.
  - `localTxMonitorServer`, `Handlers`, `Codecs'`, `identityCodecs` and
    `Tracers'` are typed with `LocalTxMonitorTx`.
  - `LedgerSupportsMempool` gains `validatedTxToLocalTxMonitorTx` and requires
    `Show (LocalTxMonitorTx blk)`. `SerialiseNodeToClientConstraints` requires
    `SerialiseNodeToClient blk (LocalTxMonitorTx blk)`.
  - `ShelleyBasedEra` gains the associated type `EraLocalTxMonitorTx` and
    `validatedTxToEraLocalTxMonitorTx`.

- The node kernel runs the Leios mini-protocols, votes and fetches endorser
  blocks.
  - `NodeKernel` gains `getLeiosDB`, `getLeiosNotifyClientStates`,
    `getLeiosAnnounceState`, `getLeiosVoteState`, `getLeiosNotifyLog`,
    `getLeiosFetchKernel` and `getTxSubmissionConfig`.
  - `NodeKernelArgs` gains `leiosDB`, `leiosAcquisitions`,
    `nextNewLeiosValidClaims`, `leiosFetchRng`, `leiosTxCacheSalt`,
    `leiosAnnouncementAgeLimits`, `maxClockSkew`, `preparedForgingLeadSlots` and
    `txTierRng`, and loses `txSubmissionLogicVersion`.
  - `mkNodeKernelArgs` takes the LeiosTxCache salt after the BlockFetch salt, a
    `ClockSkew` in place of a `SomeHeaderInFutureCheck`, the LeiosDB, the
    `LeiosAcquisitions` and `consumeNewLeiosValidClaims` after the ChainDB, a
    `TxSubmissionLogic` in place of the `TxSubmissionLogicVersion`, and the
    `PreparationLeadSlots`.
  - `LowLevelRunNodeArgs` gains `llrnWithLeiosDB` and `llrnLeiosTxCacheSalt`.
    Custom node setups must supply an independent, securely random pair of
    `Word64`s. `StdRunNodeArgs` gains `srnLeiosAnnouncementAgeLimits`.
  - `Ouroboros.Consensus.Node.Tracers.Tracers` gains `leiosDbTracer`,
    `leiosFetchClientTracer`, `leiosFetchServerTracer`, `leiosVoteStateTracer`
    and `leiosVotingTracer`.
  - `Codecs`, `Apps`, `ByteLimits` and `Handlers` in
    `Ouroboros.Consensus.Network.NodeToNode` gain fields for the LeiosNotify and
    LeiosFetch mini-protocols, which run as hot mini-protocols on
    `NodeToNodeV_16` and later. The `Tracers` of that module gain
    `tLeiosNotifyTracer` and `tLeiosFetchTracer`. `mkApps` requires
    `Hashable addrNTN`.
  - `ConfigEnv` of the ChainSync client gains `leiosMsgRollForwardCallback` and
    `leiosJumpAcceptedCallback`, and `hChainSyncClient` of `Handlers` takes the
    `LeiosFetchPeer` of the peer, if the version has the Leios mini-protocols.
  - `CurrentSlot` also carries the wall-clock onset of the current slot, which
    `knownSlotWatcher` also passes to the action.
  - `IOLike` gains `checkIfIO :: proxy m -> Maybe (IO :~: m)`. The IO instance
    returns `Just Refl`; instances for other monads must return `Nothing`.

- The node-to-client ChainSync server sends each block that certifies an
  endorser block with the transactions of the endorser block in the block
  body. Other blocks are sent as stored.
  - `chainSyncBlockServerFollower` gives each block together with the header:
    `WithPoint blk (Header blk, Serialised blk)`.
  - `chainSyncBlocksServer` also takes the block config, the codec config and a
    `LookupEndorserBlock m`. It needs `BlockSupportsProtocol`,
    `BlockSupportsLeios`, `DecodeDisk` and `EncodeDisk` instead of
    `HasHeader (Header blk)`.
  - `hChainSyncServer` also takes a `LookupEndorserBlock m`, and `mkHandlers`
    needs `BlockSupportsLeios` and `SerialiseDiskConstraints`.
  - `chainSyncServerForFollower` takes a function that prepares each block
    before it is sent, given the point before it. Pass `\_ -> pure` to send
    blocks as they are.

- Built against `ouroboros-network` 3.0.0.0, `network-mux` 2.0.0.0,
  `cardano-diffusion` 2.0.0.0 and `cardano-config` 4.0, which reads format
  version 4 of the node configuration.
  - `rnTxSubmissionLogicVersion` of `RunNodeArgs` is replaced by
    `rnTxSubmissionLogic`, a `TxSubmissionLogic` from `cardano-config`:
    `TxSubmissionLogicV1`, or `TxSubmissionLogicV2` with a
    `NodeTxSubmissionConfig`.
  - `Ouroboros.Consensus.Network.NodeToNode.mkHandlers` and
    `Ouroboros.Consensus.Node.mkNodeToNodeApps` no longer take a
    `TxSubmissionLogicVersion`.

- Peras:
  - Peras certificate forging can return `PerasCertTooLargeError` instead of
    producing a certificate estimated to exceed the configured size limit.
  - `BlockSupportsPeras` requires `TxLimits blk` and
    `HasSizeForBlockBodyInclusion (TxMeasurePhase1 blk) (PerasCert blk)`.
  - The new class `PerasProtocol` gives the `PerasLedgerView`
    (`getPerasLedgerView`).
  - `objectDiffusionOutbound` takes an idle timeout and requires `MonadTimer`
    instead of `MonadSTM`.

- The ledger analyses of db-analyser apply the endorser block a block certifies
  before the block. `FromLedgerState` carries the `ResolveEndorserBlock`, and
  `benchmarkLedgerOps` reports `endorserBlockTime` and `mut_endorserBlock`.

### Non-Breaking

- The node stores endorser blocks and their transactions in a LeiosDB
  (`Ouroboros.Consensus.Storage.LeiosDB`): `leios.vol.db` beside the
  VolatileDB and `leios.imm.db` beside the ImmutableDB. It replaces the unused
  LeiosDB of 5.x with an incompatible API and file format; delete any existing
  LeiosDB files.
  - Readers and writers address endorser blocks by `LeiosPoint`, and
    transactions by `TxOffset`. `lookupEndorserBlock` gives an endorser block
    with all transactions.
  - The ChainDB promotes the endorser blocks that immutable blocks certify,
    garbage-collects the rest, and truncates the immutable partition to the
    ImmutableDB when it opens. A closure missing at promotion stops the node.
  - `db-truncater --leios` truncates both files, and the node traces the
    LeiosDB to `leiosDbTracer`.

- New LeiosNotify mini-protocol (`Ouroboros.Consensus.MiniProtocol.LeiosNotify.*`),
  numbered as the cardano-blueprint numbers it, through which nodes relay
  endorser block announcements, offers and votes. The node disconnects a peer
  that sends one an honest peer would not.
  - The node keeps what it relays in the new
    `Ouroboros.Consensus.Leios.AnnounceState`, `Ouroboros.Consensus.Leios.NotifyLog`
    and `Ouroboros.Consensus.Leios.VoteState`. It relays an announcement within
    the `LeiosAnnouncementAgeLimits` (`defaultLeiosAnnouncementAgeLimits`; a
    network whose immutable tip is only minutes old, such as a test network,
    needs smaller ones from `mkLeiosAnnouncementAgeLimits`), and a vote until
    the end of the diffusion period.
  - `Ouroboros.Consensus.Tracing.LeiosNotify` formats the messages a node sends
    and receives, and `TraceLeiosVoteState` is formatted too.

- New LeiosFetch mini-protocol (`Ouroboros.Consensus.MiniProtocol.LeiosFetch.*`),
  numbered as the cardano-blueprint numbers it, through which the node fetches
  endorser blocks and their transactions from the peers that offer them, and
  serves them from the LeiosDB. An endorser block is sent CBOR-in-CBOR in
  `MsgLeiosBlock`, and `MsgLeiosBlockTxsRequest` names transactions with a
  CIP-164 bitmap.
  - The node fetches the endorser blocks named by verified certificates first,
    and none of the transactions already in the mempool.
  - The client disconnects a peer that replies as an honest one would not
    (`ExnLeiosFetchInvalidReply`), and rejects an endorser block that references
    a transaction which definitely exceeds `maxTxSize`. The ingress limit is
    66 MB for the initiator and 1 MB for the responder.
  - Each endorser block and closure the node acquires is emitted on
    `LeiosAcquisitions` (`Ouroboros.Consensus.Leios.Acquisitions`), from which
    the ChainDB learns of it and the LeiosNotify servers offer it.
  - `Ouroboros.Consensus.Tracing.LeiosFetch` formats the messages a node sends
    and receives, and the bytes the client receives count as metrics
    (`leiosFetchBodyGoodBytes`, `leiosFetchTxsGoodBytes` and so on).

- The node votes for the endorser block announced by the tip of the
  selection, if the transactions apply and the election did not equivocate.
  It votes once per election, with each BLS key that holds a seat.
  It aggregates the votes into a certificate once they reach quorum.

- New `Ouroboros.Consensus.Leios.Cert`, which gives the claim of a Leios
  certificate in a block (`leiosClaim`) and verifies it against the committee in
  the ledger view at the slot of the block (`verifyLeiosClaim`). A peer whose
  headers claim two endorser blocks certified for one election is disconnected
  (`ExnLeiosTwoCertificationClaims`).

- New `Ouroboros.Consensus.Leios.TxCache`, the LeiosTxCache: an in-memory
  index of the transactions recent endorser blocks reference, so the node
  fetches and validates each once. A failure of the salted hash table
  (`ExnMutableHashTable`) or a configuration too small for it
  (`ExnLeiosTxCacheConfig`) shuts the node down.

- The Dijkstra endorser-block capacity is zero while the committee of the
  epoch cannot reach a quorum, that is while the seats with a voting key hold less
  stake than the quorum threshold. The mempool then makes no room for endorser
  blocks, and producers announce none.

- New metrics: `cumulativeTxs`, `cumulativeTxBytes`, `cumulativeTxExUnitsMem` and
  `cumulativeTxExUnitsSteps` of the transactions applied through each block,
  and `mempoolGetSnapshotForLastDuration`, `mempoolGetSnapshotForLastStepCount`,
  `mempoolGetSnapshotForEndReachedCount` and
  `mempoolGetSnapshotForTimeoutReachedCount` of taking mempool snapshots.

- New in `Ouroboros.Consensus.Leios.Types`: `TxOffset`, `LeiosTx`,
  `TxLocation`, `hashLeiosTx`, `minCertificationSlot`, `LeiosEbByteSizes`,
  `LeiosMempoolTxs`, `ForgedEndorserBlock` and `forgeLeiosEb`,
  `SerialisedEndorserBlock`, `hashSerialisedEndorserBlock`,
  `encodeSerialisedEndorserBlock`, `decodeSerialisedEndorserBlock` and
  `endorserBlockBytes`. It re-exports `Serialised`.
- New `getKnownEndorserBlock` in
  `Ouroboros.Consensus.Storage.ChainDB.Impl.Query`.
- New in `Ouroboros.Consensus.Ledger.SupportsMempool`: `VersionWord16`, a major
  protocol version in 16 bits, and `toVersionWord16`.

- New `GetStakePoolState` query, with tag 40 (see
  [an issue of `cardano-ledger`](https://github.com/IntersectMBO/cardano-ledger/issues/6147)),
  and `GetLeiosCommittee` query, with tag 41, answered by
  `queryLeiosCommittee` of cardano-ledger (see [cardano-ledger#6146](https://github.com/IntersectMBO/cardano-ledger/issues/6146)).
  Both need `ShelleyNodeToClientVersion16`, which the new
  `CardanoNodeToClientVersion20` has and `NodeToClientV_24` maps to.
- Support `NodeToNodeVersion` `NodeToNodeV_17` for Cardano and Shelley blocks.

- Peras: added `HasSizeForBlockBodyInclusion` to measure objects included in a
  block body, `PerasCertSize` with a Dijkstra default of 40,000 bytes,
  `perasCertSizeUpperBound` to bound the size of a `V1.PerasCert` without
  serialising it, and `splitAfterTxSizeWithInitSize` and
  `splitAfterTxSizeWithInitSizeOn`, which supersede `splitAfterTxSize` and
  `splitAfterTxSizeOn`.
- Support the Object Diffusion `MsgServerIdle` message: return agency after a
  bounded wait so the client can terminate gracefully. Add
  `byteLimitsPerasCertDiffusion` and `byteLimitsPerasVoteDiffusion`.
- `LogFormatting` instances for `VoidPerasError blk`, `V1.PerasError blk`,
  `PerasConversionError`, `WFAError`, `VotingCommitteeError crypto` (with
  `WFALS` and `EveryoneVotes`), and `PolyPraosValidationErr` of `Praos` and
  `Praos2`.

- New `Ouroboros.Consensus.Util.SparseBitmap`, a non-empty, chunked sparse
  bitmap, over `Ouroboros.Consensus.Util.NonEmptyBitmap`, vendored from
  cardano-base until it releases one.

### Patch

- Apply Peras-specific message byte limits to certificate and vote diffusion,
  including object ID requests and replies, batched objects, and CBOR framing.

- `Ouroboros.Consensus.Storage.ChainDB.Impl.Background` now builds the chain
  selection starvation tracer with `(>$<)` instead of `mkTracer`, so that it
  inherits whether the underlying ChainDB tracer emits at all.

- Traces for `PerasVoteDB.AddVote` and `PerasCertDB.AddCert` now also print the
  vote and certificate being added, respectively.

- A node that uses kes-agent now shuts down on SIGINT and SIGTERM, and
  reconnects to kes-agent after 10 seconds instead of about 116 days.

- The Dijkstra transaction measure counts the reference scripts of
  sub-transactions too, as the ledger does. Before, a forged block or endorser
  block could exceed the ledger's reference script limits.

- The forge validates the header of the block it forged before announcing the
  endorser block or adding the block to the ChainDB. A block with an invalid
  header is traced as `TraceForgedInvalidBlock` and dropped, so that peers do
  not disconnect from the node.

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
