### Breaking

- db-analyser's ledger analyses apply the endorser block a block certifies
  before the block, instead of failing on it. `FromLedgerState` carries the
  `ResolveEndorserBlock` to do so.
- `benchmarkLedgerOps` reports `endorserBlockTime` and `mut_endorserBlock`,
  the cost of resolving and applying that endorser block. Its tables read
  counts towards `tableReadTime`.
