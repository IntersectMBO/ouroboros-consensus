# PR #2513: LeiosFetch iteration benchmarks

This packages the review's before/after measurements of one ready
`leiosFetchDecisionLoop` iteration, plus two small optimization prototypes.
[RESULTS.md](RESULTS.md) contains the eleven-row table and distributions.
Recorded samples, allocation, environment and per-suite timings are under
[results/](results/). All eleven rows have 30 repetitions and three samples per
variant per repetition. The nine original rows and two additional
2,160-unfinished rows are separate batches. Timings are medians of the 30
within-repetition medians; allocation is cumulative MiB per iteration.

## Revisions to share

The benchmark commit is based on consensus
`6b1098f09626e8e94c7a18f4499432cf325ed155`: PR #2513 rebased on main
`89d8569de16c99bbea4d160bdd728e5c5ddd64fc`, with sparse-bitmap and network-build
compatibility fixes. It is a descendant of that measured revision, so sharing
the benchmark branch tip includes the necessary consensus history.

Use network `f547976a666f0ac80a2c5446688186fc43493deb`. Compared with Marcin's
published `59c641143cfcf8a1713b32877f6af813f236ff7d`, this adds:

* `aebd8a3f889f6755bf00c593d0dc726fd501596c`: fix the KeepAlive registry's Set import.
* `f547976a666f0ac80a2c5446688186fc43493deb`: adapt progress-driver tests to the mux API.

The consensus project pins this network revision. When the local network
commits are shared through a separate fork/branch, `--network` below uses a
checkout directly instead of fetching that pin from the upstream URL. It
creates and removes an ignored local project file; it does not alter
`cabal.project` or the network checkout.

Original PR head: `588f250d3ba436c93fe74c09a8f71688d78e0f57`.
The old policy is copied from original base
`84dd45616b4c8a0fe7eb936977b87ed4037e9463`, with only its module name changed.
See [provenance.json](provenance.json) for measured source hashes and revisions.
PR #2559 was not cherry-picked: its unmerged stack dependencies made that a
separate task. Production code is unchanged by this benchmark commit, and the
optimization prototypes are benchmark-only copies.

## Build and run

Use the repository's usual development environment. The recorded measurements
used GHC 9.12.2, Cabal 3.16.1.0 and one RTS capability. Python 3.10+ with only
the standard library drives repetitions and reporting.

From the consensus repository root, with a network checkout at the revision
above:

```sh
# Quick integration/equivalence check: all eleven scenarios, one sample per mode.
python3 ouroboros-consensus/bench/leios-fetch-iteration/run.py \
  --network ../ouroboros-network --runs 1 --samples 1

# The full 30-repetition comparison, three samples per mode and repetition.
python3 ouroboros-consensus/bench/leios-fetch-iteration/run.py \
  --network ../ouroboros-network

# Just the two new rows, with the same 30-repetition defaults.
python3 ouroboros-consensus/bench/leios-fetch-iteration/run.py \
  --network ../ouroboros-network \
  --scenario old2160-completed2160-fullcredit \
  --scenario old2160-completed7840-fullcredit
```

Output defaults to the ignored `runs/<UTC timestamp>/` directory beside this
README. `--output DIR` chooses another new directory. It records raw samples,
per-process CSV/logs, source and binary hashes, revisions, settings, summaries
and a SHA256 manifest. Scenario order alternates; mode order rotates. Fixtures
reset before every sample. Each scenario uses a separate process. The recorded
nine-row batch took 8m42s; the two-row batch took 2m42s, excluding compilation.
Plan for roughly 11–12 minutes to repeat all eleven on the measured machine.

The runner builds through Cabal at O1 in the separate
`dist-newstyle-leios-fetch-iteration` directory and discovers the executable
with `cabal list-bin`. `--builddir`, `--project-file`, `--offline`, and
`--binary PATH` support existing build setups. With a project already providing
the correct network revision, the underlying component can also run directly:

```sh
cabal run ouroboros-consensus:bench:leios-fetch-iteration-bench \
  --enable-optimization=1 -- \
  old2160-completed2160-fullcredit 3 1 +RTS -T -N1 -RTS
```

Arguments are `SCENARIO SAMPLES MODE_ROTATION`; `--list` lists scenarios and
`--check` runs supplemental untimed equivalence checks. The runner always runs
these supplemental checks as well as the scenario's own equivalence check.

## Regenerate the recorded table without running benchmarks

```sh
python3 ouroboros-consensus/bench/leios-fetch-iteration/summarize.py \
  ouroboros-consensus/bench/leios-fetch-iteration/results/original-nine \
  ouroboros-consensus/bench/leios-fetch-iteration/results/additional-two \
  --output /tmp/leios-fetch-recorded-summary
```

This reproduces all numeric cells in RESULTS.md from 4,950 recorded samples,
including the copied-policy control. A fresh run's output is summarized with
the same script. Input batches must contain disjoint scenario sets.

## What is measured

`Fixture.runCurrentCore` copies the PR's ready iteration: deadline lookup,
already-ready wakeup, clock and uncontended coordinator lock, actual offers and
timestamp snapshots, expiry/penalty/blocked-observation preparation,
`Decision.assignRequestsObserved` with runtime admission and publication, lock
release and null-tracer observation traversal. Both optimization variants use
that same scope in `Comparison.run`.

`Fixture.runOldCoreWithCredit` copies the corresponding old iteration:
already-ready signal, clock and lock, offer snapshot, original
`Decision.leiosFetchLogicIteration`, actual `pruneOffers` application, request
queue publication and final clock. Old offers are prepared using that old
policy until its no-admission result is stable. The young-body-arrival fixture
first cleans the completed basis, then adds the new offers. One-time bulk offer
cleanup is not repeatedly charged to a steady-state iteration.

No deliberate rate-limit sleep or readiness wait is timed. Fixed shared ledger
inputs and a supplied priority horizon replace ledger forecast/horizon queries;
offers carry trusted bounds. There is no concurrent contention, storage work,
transaction validation, reply handling or real tracing sink in the timer.
Natural GC is timed; explicit major GC before and after the sample is outside
the timer. The post-GC RTS counter flush supplies cumulative allocation.

Five modes run together:

| Mode | Meaning |
|---|---|
| BeforePR | Original policy with native defaults: 5 MB ordinary-peer credit and 64 KiB job target. |
| Installed | Unmodified PR library: 256 KiB credit and 20 kB job target. |
| CopiedOriginal | The same PR assignment policy copied into the benchmark, to control for code generation. |
| LookupOnly | Snapshot raw timestamp maps, then look up peer/point before selecting its closure timestamp. |
| LookupAndFilter | Direct lookup plus a temporary priority-candidate filter excluding completed pools and forge-owned states. |

Both prototypes preserve the full outstanding/focus/offer state and the runtime
admission rechecks. The pure timestamp lookup closes over the same atomic
snapshot, without extra TVar reads or a mutable cache. Filtering preserves
relative priority order and avoids an intermediate filtered Map. The policy
copies can be checked/regenerated against this checkout:

```sh
python3 ouroboros-consensus/bench/leios-fetch-iteration/generate-prototypes.py --check
python3 ouroboros-consensus/bench/leios-fetch-iteration/generate-prototypes.py
```

Every scenario compares the installed policy with all three copied/prototype
modes before timing: complete EB/focus/pruning state, requested-job indices,
coverage, PRNG representation, physical leases, attempt work/clocks and queued
command keys must agree. Observation counts agree too. Supplemental checks
exercise fresh TX admissions, body admissions and missing timestamp metadata.
Each timed result must also match its warmup outcome count.

## Fixtures and practical limits

There are 25 ordinary peers. Each unfinished acquired EB has four 4,096-byte
references: a 149-byte encoded body and a 16,384-byte closure, one job under both
policies. Bodies pass the production size validator plus an explicit 16 KiB
per-reference cap. These are synthetic reference metadata, not ledger-valid
transaction encodings or a replay of a full chronological history. Immutable
pools and identical peer maps are shared where possible, favoring locality.

Completed focuses remain retained with empty job pools. The table separately
counts completed and unfinished focuses. Old unfinished points use the same
priority branch; see `Main.scenario` for exact slot spacing and horizons.
Credit-exhausted cases use unrelated queued debt through real PR admission;
the old policy's byte counter is filled to its own credit cap. Both make zero
new admissions. The fixtures compare saturation under each version's defaults.

These measurements do not establish a whole-node failure cascade or prove full
adversarial reachability. They identify repeatable iteration costs in the
specified retained states. Some before-PR scenarios also exceed 20 ms.

## Compiler workaround and packaging

The standalone investigation reproduced invalid Map results and a crash with
GHC 9.12.2 at O1. Disabling worker-wrapper only in the driver modules avoided it;
doing so only in the old policy did not. No matching upstream ticket or minimal
compiler reproducer has been established. Fixture, Comparison and Main retain
that scoped workaround. The production library and both assignment-policy
copies retain normal worker-wrapper optimization. The harness disables
full-laziness/CSE as before; policy copies explicitly restore those two options.

Packaging renames driver modules, adds a normal Cabal entry point and portable
scripts, and adds untimed checks. Timed operations, fixtures and policy copies
are preserved. The recorded results precede packaging; they are not a claim
that a newly compiled executable will reproduce identical timings on another
machine. No GHC profiling build is required.

## Packaging validation

The Cabal component was built at O1 with GHC 9.12.2. Its portable runner was
checked with one sample of every mode in all eleven scenarios, plus the three
supplemental equivalence fixtures. All checks passed. The baseline file was
verified against its original Git revision, and regenerated summaries matched
every numeric cell of the shared eleven-row table exactly. Packaging validation
does not replace the recorded 30-run measurements.
