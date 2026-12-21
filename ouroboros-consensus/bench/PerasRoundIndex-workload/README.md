# Historical round index workload

This synthetic workload compares the current interval index with `Data.Set`.
It measures the number of entries and estimates live heap as the indexes grow.

From the repository root, in the project Nix environment:

```sh
cabal run ouroboros-consensus:bench:PerasRoundIndex-workload -- \
  --rounds 350400 --failure-probability 0.000001 \
  --gap 780 --sample-every 5000 --runs 10 --seed 1 \
  --output round-index-results.csv
```

Each eligible round succeeds or fails independently, with the specified failure
probability. A success inserts its round. A failure creates an absent round and
is followed by `--gap` more absent rounds before the next attempt. The default
350,400 rounds is approximately one year at 90 seconds per round. These are
synthetic assumptions, not a model of the full Peras protocol or a prediction
of its failure probability. Histories are inserted in order; delayed delivery,
missing certificates, correlated failures and disk operations are not modeled.

Each seed produces the same history for both indexes, measured in separate
processes. The CSV contains one row per index, seed and sampled round, including
round zero and the final round. `index_entries` counts stored rounds for the set
and disjoint intervals for the interval index. `successes` and `failures` count
eligible attempts; cooldown rounds are neither. Seed and workload parameters
are included for reproducibility.

After a major garbage collection, the process samples its whole live heap and
subtracts an empty-index baseline. `current_delta_bytes` and the running
`peak_delta_bytes` are estimates of the index's effect on live heap, not exact
retained sizes; they include runtime and benchmark overhead. The peak only
covers sampling points, not transient allocation peaks. Small deltas can be
negative. Smaller `--sample-every` values capture more detail but increase
runtime and garbage collection overhead. `baseline_live_bytes` records the
whole-process baseline.
