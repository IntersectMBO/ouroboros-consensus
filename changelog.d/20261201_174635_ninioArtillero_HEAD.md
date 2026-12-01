### Breaking

- `SerialiseDiskConstraints` now requires `PerasCertDbSerialiseConstraints`,
  i.e. `EncodeDisk` and `DecodeDisk` instances for `PerasCert blk`. The
  constraint synonym is re-exported from `Ouroboros.Consensus.Node.Run` and
  `Ouroboros.Consensus.Storage.ChainDB`.
- `ShelleyCompatible` and `SerialiseHFC` gain the corresponding superclasses.

### Non-Breaking

- Add `EncodeDisk` and `DecodeDisk` instances for `VoidPerasCert`, the V1 and
  mock Peras certificates, and the hard fork combinator's `OneEraPerasCert`.
