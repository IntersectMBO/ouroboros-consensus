# Consensus benchmarks

We are in the process of adding component level microbenchmarks for Consensus.

We check for regressions in performance on CI.

## Mempool Benchmark

We started with microbenchmarks for adding transactions to the mempool. The
mempool benchmarks can be run using the following command.

```sh
cabal new-run ouroboros-consensus:mempool-bench
```

## ChainSync Client Benchmark

To aid the refactoring of the ChainSync client, we added a benchmark for it in [PR#823](https://github.com/IntersectMBO/ouroboros-consensus/pull/823). The benchmark could be invoked as follows:

```sh
cabal new-run ouroboros-consensus:ChainSync-client-bench -- 10 10
```

## PerasCertDB Benchmark

We have a microbenchmark for the boosted chain fragment weight calculation, which could be run as follows:

```sh
cabal run ouroboros-consensus:PerasCertDB-bench -- +RTS -T -A32m -RTS
```

We request GHC runtime system statistics with `-T` to get a memory usage estimate, and also request a large nursery with `-A32m` to minimise garbage collection. See `tasty-bench` [documentation](https://github.com/Bodigrim/tasty-bench?tab=readme-ov-file#troubleshooting) for more tips.

The `cert-db` group measures bounded `getCertsAfter` queries for cached and
historical certificates, raw file reads, and `getWeightSnapshot` for different
numbers of cached certificates. Run just these benchmarks with:

```sh
cabal run ouroboros-consensus:PerasCertDB-bench -- --pattern cert-db +RTS -T -A32m -RTS
```

The fixture uses mock certificates with one voter and creates real files in a
temporary directory. Setup and writes are outside the measurements. Historical
queries include file open, read, integrity check and decoding; raw reads include
only opening and reading the file. The fixture is read repeatedly, so the OS
page cache is likely warm: these are not measurements of cold storage or real
certificate cryptography. Set `TMPDIR` to a directory on the filesystem you
want to measure. Compare cache and historical measurements on the same machine
and filesystem; their difference is an estimate, not a direct disk timer.

To compare the interval index with the previous `Data.Set` representation:

```sh
cabal run ouroboros-consensus:PerasCertDB-bench -- --pattern round-index +RTS -T -A32m -RTS
```

The cases build 10,000 consecutive rounds in ascending and descending order,
build 10,000 fragmented rounds, insert just below the newest fragmented round,
and retrieve 128 rounds from the middle. Tasty-bench reports time and allocation;
the retention workload below measures whole-process live heap, not the retained
size of either index in isolation.
The database's `getCertIds` API still expands all historical rounds into a
`Set`; the certificate inclusion view uses that API. Diffusion membership
checks use the compressed index directly. Neither these microbenchmarks nor the
retention graph measure the temporary allocation from `getCertIds`.

For frequency under an actual workload, build the node and consensus library
with GHC profiling enabled and run the node with `+RTS -p -RTS`. The resulting
`.prof` file reports entries and time for the `PerasCertDB.weightSnapshot`
cost centre. Entries count evaluated snapshot constructions, not necessarily
calls to the lazy STM query; STM retries and sharing can affect the count.
Divide the count by the observed workload duration or number of processed blocks
to compare workloads. Profiling adds overhead, so use the non-profiled benchmark
for timing. The microbenchmark does not predict node-level call frequency.

### Long-running certificate retention workload

`PerasCertDB-workload` adds certificates with distinct rounds and boosted
points, periodically advances GC, and writes sampled measurements to CSV. Run
each scenario in a separate process so measurements do not include another
scenario's database:

```sh
mkdir -p peras-workload-results
cabal run ouroboros-consensus:PerasCertDB-workload -- healthy peras-workload-results/healthy.csv +RTS -T -RTS
cabal run ouroboros-consensus:PerasCertDB-workload -- temporary peras-workload-results/temporary.csv +RTS -T -RTS
cabal run ouroboros-consensus:PerasCertDB-workload -- persistent peras-workload-results/persistent.csv +RTS -T -RTS
python3 ouroboros-consensus/bench/PerasCertDB-workload/plot.py \
  peras-workload-results/healthy.csv peras-workload-results/temporary.csv \
  peras-workload-results/persistent.csv --output peras-workload-results/retention.png
```

The plotting script requires Python and matplotlib. Each run defaults to 1,500
rounds, a 128-round volatile window, a sample every 50 rounds, and GC every 25
rounds. Override all four values after the output path, for example `3000 256
100 25`. Temporary failures are injected after the first third of the run until
two thirds; persistent failures start at the same point and continue to the end.
Files are created in a temporary directory under `TMPDIR`, then removed.

To compare whole-process heap before and after a change, save all three scenario
CSVs in separate directories on each revision, using the same workload options,
and run:

```sh
python3 ouroboros-consensus/bench/PerasCertDB-workload/compare-indexes.py \
  peras-workload-before peras-workload-after --output comparison.png
```

`live_heap_bytes` is the entire process's live **Haskell** heap after a major
GC; it is not the exact size of the cache, process RSS, or operating-system
page cache. The volatile and pending counts are observed by checking whether
each successful query opens a file and comparing the round with the last GC
boundary; historical rounds are counted from successful write events. The
workload checks that every indexed certificate is readable at each sample.
Logical file bytes and file counts include partially written files; they do not
include filesystem metadata, allocated blocks, or other databases. Mock
certificates have one voter, so their memory and disk sizes are not production
estimates. These measurements include an explicit major GC and full query at
each sample and therefore should not be used as a throughput benchmark.
