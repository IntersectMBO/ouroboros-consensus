# leios-agda

An Agda model of the LeiosNotify and LeiosFetch mini-protocols: the CDDL
message types, the state machines with their agencies and codec byte limits,
every constant the implementation checks against, and the property

> for every valid `MsgLeiosBlockTxsRequest` there MUST be a valid
> `MsgLeiosBlockTxs` response (one that answers it exactly AND fits the
> codec's `StBlockTxs` byte limit, since an over-limit reply costs the
> server its connection).

Checked with Agda 2.8.0 and agda-stdlib 2.3:

```
agda Leios/Properties.agda   # e.g. via
nix shell --impure --expr 'with import <nixpkgs> {}; agda.withPackages (p: [ p.standard-library ])' \
  --command agda Leios/Properties.agda
```

## Modules

- `Leios.Protocol` — generic agency + typed transition traces.
- `Leios.Constants` — split into **true constants** (design choices and CBOR
  encoding facts, stated as literals, protocol-specific ones prefixed
  `leiosFetch…`/`leiosNotify…`) and **derived parameters**, calculated here
  exactly as the implementation calculates them:
  `leiosFetchBlockTxsByteLimit = withMargin leiosFetchMaxTxsRequestBytesSize`
  (550000), `minEbRefBytes` from `cborIntBytesSize` + `hashBytes` (35),
  `maxTxsPerEndorserBlock = maxEndorserBlockBytesSize / minEbRefBytes` (17142),
  `leiosFetchPerTxWireOverheadMax = cborInCborTagBytes + cborIntBytesSize
  word32MaxBound` (7). The one *ledger protocol parameter*,
  `maxEndorserBlockTxsSize`, is deliberately not defined: the property stands
  or falls with it.
- `Leios.Messages` — the CDDL payloads (`point`, `eb_references`, roaring-style
  `bitmaps` with their selection-mask semantics, opaque `tx`) and the wire-size
  accounting of a `MsgLeiosBlockTxs` (≤7 B framing + per-tx CBOR-in-CBOR
  header of 4/5/7 B).
- `Leios.LeiosNotify`, `Leios.LeiosFetch` — states, agency, messages, byte
  limits of each mini-protocol.
- `Leios.LeiosNotify.Lifecycle` — a refinement of the LeiosNotify machine:
  framing states paired with an elections ledger and a per-point phase map.
  An announcement names exactly one point but a point may be announced many
  times; each `(issuer, election slot)` announces at most once (equivocation
  is not expressible — `no-equivocation`); offers are per point, in order
  announcement → block offer → txs offer, each at most once, by typing.
  `erase` shows every refined trace is a plain protocol trace;
  `closure-lifecycle` proves the three events occur in order for every point
  that reached `closureOffered`. (Stricter than the implementation in one
  respect: the real client tolerates the two offers in either order.)
- `Leios.Properties` — validity predicates mirroring the implementation
  (`FetchValidEB` = what `processLeiosBlock` + the codec check on body
  arrival; `HoldsClosure` = the meaning of `MsgLeiosBlockTxsOffer`;
  `Matches` = `checkJobSize`/`checkJobCommitment`), and:
  - `WithParams.blockTxsRequest-always-answerable` — the property, proved
    under the single hypothesis
    `leiosFetchMsgBlockTxsFramingBytes + maxEndorserBlockTxsSize +
    leiosFetchPerTxWireOverheadMax * maxTxsPerEndorserBlock ≤
    leiosFetchBlockTxsByteLimit`;
  - `PreEnv` — the hypothesis discharged for the pre-env value 260000
    (7 + 260000 + 119994 = 380001 ≤ 550000);
  - `CIP-Counterexample` — for CIP-0164's 12 MB the hypothesis is false and
    necessarily so: an EB claiming a single 600 kB "tx" passes every
    fetch-time check, yet its only honest reply takes 600014 B > 550000 B.

The hypothesis is exactly the invariant the Haskell comment at
`LeiosFetch/Decision.hs` (`maxJobBytesSize`/`maxRequestBytesSize` being
"technically soft") gestures at, made precise: nothing at fetch time bounds a
*single claimed* tx size, so the only usable bounds are the ledger's sum bound
and the codec's tx-count bound.
