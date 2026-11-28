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
- `insertBody` takes the `EndorserBlock`, and `LeiosTxCache` loses its body
  type parameter. `ReferencesTxsByHash`, `PackedEndorserBlock` and
  `packEndorserBlock` are removed.
