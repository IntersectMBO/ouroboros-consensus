<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Non-Breaking

- Taking a `PackedEndorserBlock` into the `LeiosTxCache`, and evicting one,
  takes time linear in its txs again instead of quadratic.
