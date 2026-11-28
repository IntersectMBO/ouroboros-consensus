<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Breaking

- `LeiosTxCache`'s `insertBody` returns the insert summary and the locations
  of the body's txs by offset, replacing `insertBodyAndFoldl'`;
  `evictOlderThan` returns the evicted points, replacing
  `evictOlderThanFoldl'`.
- `ReferencesTxsByHash`'s `foldTxReferences` no longer passes each tx's size,
  and `PackedEndorserBlock` no longer holds them.
- `newHashTableLeiosTxCache` takes bodies of the new `HashTableBody` class,
  which `PackedEndorserBlock` is an instance of, reading each tx's key without
  building its hash.
