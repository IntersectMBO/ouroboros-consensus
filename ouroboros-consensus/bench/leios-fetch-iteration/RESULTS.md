Recorded on GHC 9.12.2, before packaging the driver modules. Original nine and additional two are separate 30-run batches (90 samples per cell). See [README](README.md) for reproduction and scope.

# LeiosFetch: one ready iteration

Cells give milliseconds followed by allocated MiB per iteration in parentheses. Each value is the median of the within-run sample medians. All variants within a scenario were measured together. A copied-original policy control is retained in the distributions table.

| Completed | Unfinished | Total | Age | Local body | Body offered | Closure offered | TX credit | Before PR | Unmodified PR | Lookup only | Lookup + filter |
|---:|---:|---:|---|---|---|---|---|---:|---:|---:|---:|
| 2,160 | 0 | 2,160 | n/a | n/a | n/a | n/a | n/a | 0.014 (0.019) | 1.111 (2.874) | 1.092 (3.039) | 0.082 (0.190) |
| 2,160 | 4 | 2,164 | Young | Missing | Yes | No | n/a | 0.133 (0.297) | 1.246 (3.243) | 1.254 (3.408) | 0.249 (0.607) |
| 2,160 | 100 | 2,260 | Old | Acquired | Yes | No | n/a | 0.016 (0.019) | 1.470 (3.333) | 1.474 (3.505) | 0.456 (0.692) |
| 2,160 | 100 | 2,260 | Old | Acquired | No | Yes | Exhausted | 0.766 (2.673) | 7.719 (9.164) | 3.312 (6.632) | 2.315 (3.819) |
| 1,160 | 1,000 | 2,160 | Old | Acquired | No | Yes | Exhausted | 8.309 (26.450) | 26.104 (38.910) | 20.930 (35.448) | 20.412 (33.987) |
| 2,160 | 1,000 | 3,160 | Old | Acquired | No | Yes | Exhausted | 8.542 (27.507) | 28.269 (41.436) | 21.866 (36.906) | 20.845 (34.099) |
| 9,000 | 1,000 | 10,000 | Old | Acquired | No | Yes | Exhausted | 9.375 (28.651) | 46.231 (59.110) | 27.110 (47.275) | 21.640 (34.616) |
| 2,160 | 2,160 | 4,320 | Old | Acquired | No | Yes | Exhausted | 19.717 (59.417) | 55.624 (83.045) | 46.271 (75.940) | 45.130 (73.128) |
| 7,840 | 2,160 | 10,000 | Old | Acquired | No | Yes | Exhausted | 21.003 (61.864) | 71.174 (97.797) | 51.502 (84.625) | 46.587 (73.622) |
| 2,160 | 7,840 | 10,000 | Old | Acquired | Yes | No | n/a | 0.024 (0.020) | 42.351 (42.342) | 42.439 (43.045) | 41.340 (40.226) |
| 2,160 | 7,840 | 10,000 | Old | Acquired | No | Yes | Exhausted | 79.196 (226.366) | 195.446 (287.223) | 167.947 (267.507) | 167.150 (264.688) |

The benchmark excludes deliberate waiting and explicit pre/post major GC; natural GC is included. Allocation is cumulative bytes allocated, not live residency. All scenarios use 25 ordinary peers and four 4,096-byte references per EB. See the benchmark README for scope, synthetic fixtures, default-limit differences and compiler settings.

| Scenario | Mode | Runs | Samples | Median ms | Run-median range ms | CV | Samples >20 ms | MiB | Timed GC ms | First-five mean ms | Last-five mean ms | Batch |
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|
| quiet-basis | BeforePR | 30 | 90 | 0.014 | 0.012–0.016 | 6.80% | 0/90 | 0.019 | 0.000 | 0.013 | 0.015 | original-nine |
| quiet-basis | Installed | 30 | 90 | 1.111 | 0.951–1.196 | 3.97% | 0/90 | 2.874 | 0.000 | 1.053 | 1.120 | original-nine |
| quiet-basis | CopiedOriginal | 30 | 90 | 1.085 | 0.980–1.149 | 3.01% | 0/90 | 2.874 | 0.000 | 1.044 | 1.092 | original-nine |
| quiet-basis | LookupOnly | 30 | 90 | 1.092 | 0.978–1.193 | 3.43% | 0/90 | 3.039 | 0.000 | 1.052 | 1.114 | original-nine |
| quiet-basis | LookupAndFilter | 30 | 90 | 0.082 | 0.071–0.094 | 6.84% | 0/90 | 0.190 | 0.000 | 0.074 | 0.082 | original-nine |
| young4-body-arrivals | BeforePR | 30 | 90 | 0.133 | 0.120–0.140 | 2.74% | 0/90 | 0.297 | 0.000 | 0.131 | 0.134 | original-nine |
| young4-body-arrivals | Installed | 30 | 90 | 1.246 | 1.117–1.295 | 2.94% | 0/90 | 3.243 | 0.000 | 1.211 | 1.245 | original-nine |
| young4-body-arrivals | CopiedOriginal | 30 | 90 | 1.247 | 1.096–1.293 | 3.11% | 0/90 | 3.243 | 0.000 | 1.195 | 1.256 | original-nine |
| young4-body-arrivals | LookupOnly | 30 | 90 | 1.254 | 1.169–1.286 | 2.19% | 0/90 | 3.408 | 0.000 | 1.211 | 1.266 | original-nine |
| young4-body-arrivals | LookupAndFilter | 30 | 90 | 0.249 | 0.224–0.260 | 2.82% | 0/90 | 0.607 | 0.000 | 0.244 | 0.247 | original-nine |
| old100-no-closure | BeforePR | 30 | 90 | 0.016 | 0.014–0.018 | 5.73% | 0/90 | 0.019 | 0.000 | 0.016 | 0.017 | original-nine |
| old100-no-closure | Installed | 30 | 90 | 1.470 | 1.330–1.533 | 2.79% | 0/90 | 3.333 | 0.000 | 1.414 | 1.480 | original-nine |
| old100-no-closure | CopiedOriginal | 30 | 90 | 1.478 | 1.329–1.523 | 3.02% | 0/90 | 3.334 | 0.000 | 1.405 | 1.475 | original-nine |
| old100-no-closure | LookupOnly | 30 | 90 | 1.474 | 1.326–1.511 | 2.45% | 0/90 | 3.505 | 0.000 | 1.420 | 1.479 | original-nine |
| old100-no-closure | LookupAndFilter | 30 | 90 | 0.456 | 0.417–0.490 | 2.96% | 0/90 | 0.692 | 0.000 | 0.440 | 0.459 | original-nine |
| old100-fullcredit | BeforePR | 30 | 90 | 0.766 | 0.667–0.799 | 3.21% | 0/90 | 2.673 | 0.000 | 0.740 | 0.767 | original-nine |
| old100-fullcredit | Installed | 30 | 90 | 7.719 | 7.145–7.994 | 2.33% | 0/90 | 9.164 | 1.710 | 7.539 | 7.760 | original-nine |
| old100-fullcredit | CopiedOriginal | 30 | 90 | 7.632 | 7.158–7.906 | 2.03% | 0/90 | 9.165 | 1.696 | 7.402 | 7.729 | original-nine |
| old100-fullcredit | LookupOnly | 30 | 90 | 3.312 | 2.888–3.395 | 3.08% | 0/90 | 6.632 | 0.031 | 3.149 | 3.307 | original-nine |
| old100-fullcredit | LookupAndFilter | 30 | 90 | 2.315 | 2.060–2.395 | 2.84% | 0/90 | 3.819 | 0.000 | 2.222 | 2.294 | original-nine |
| old1000-total2160-fullcredit | BeforePR | 30 | 90 | 8.309 | 7.319–8.900 | 3.51% | 0/90 | 26.450 | 1.154 | 7.917 | 8.327 | original-nine |
| old1000-total2160-fullcredit | Installed | 30 | 90 | 26.104 | 23.154–28.863 | 3.44% | 90/90 | 38.910 | 2.316 | 24.950 | 26.122 | original-nine |
| old1000-total2160-fullcredit | CopiedOriginal | 30 | 90 | 26.150 | 23.782–27.375 | 2.73% | 90/90 | 38.910 | 2.315 | 25.139 | 26.182 | original-nine |
| old1000-total2160-fullcredit | LookupOnly | 30 | 90 | 20.930 | 18.448–22.647 | 3.41% | 84/90 | 35.448 | 0.171 | 20.144 | 20.990 | original-nine |
| old1000-total2160-fullcredit | LookupAndFilter | 30 | 90 | 20.412 | 18.053–22.498 | 3.54% | 80/90 | 33.987 | 0.173 | 19.564 | 20.505 | original-nine |
| old1000-fullcredit | BeforePR | 30 | 90 | 8.542 | 7.485–9.023 | 3.00% | 0/90 | 27.507 | 1.086 | 8.189 | 8.641 | original-nine |
| old1000-fullcredit | Installed | 30 | 90 | 28.269 | 25.364–30.108 | 2.84% | 90/90 | 41.436 | 2.170 | 27.199 | 28.616 | original-nine |
| old1000-fullcredit | CopiedOriginal | 30 | 90 | 28.459 | 25.543–29.597 | 2.67% | 90/90 | 41.436 | 2.221 | 27.539 | 28.605 | original-nine |
| old1000-fullcredit | LookupOnly | 30 | 90 | 21.866 | 19.378–23.258 | 2.99% | 87/90 | 36.906 | 0.175 | 21.232 | 22.178 | original-nine |
| old1000-fullcredit | LookupAndFilter | 30 | 90 | 20.845 | 18.340–22.082 | 2.91% | 81/90 | 34.099 | 0.176 | 19.993 | 21.083 | original-nine |
| old1000-completed9000-fullcredit | BeforePR | 30 | 90 | 9.375 | 8.370–9.643 | 3.19% | 0/90 | 28.651 | 1.419 | 8.956 | 9.466 | original-nine |
| old1000-completed9000-fullcredit | Installed | 30 | 90 | 46.231 | 42.202–47.151 | 2.43% | 90/90 | 59.110 | 6.681 | 44.371 | 46.229 | original-nine |
| old1000-completed9000-fullcredit | CopiedOriginal | 30 | 90 | 46.343 | 42.489–47.612 | 2.46% | 90/90 | 59.111 | 6.697 | 44.265 | 46.194 | original-nine |
| old1000-completed9000-fullcredit | LookupOnly | 30 | 90 | 27.110 | 24.019–27.922 | 3.16% | 90/90 | 47.275 | 0.814 | 25.861 | 27.226 | original-nine |
| old1000-completed9000-fullcredit | LookupAndFilter | 30 | 90 | 21.640 | 19.374–22.149 | 2.93% | 84/90 | 34.616 | 0.171 | 20.661 | 21.832 | original-nine |
| old2160-completed2160-fullcredit | BeforePR | 30 | 90 | 19.717 | 17.308–20.719 | 4.63% | 18/90 | 59.417 | 3.084 | 17.687 | 19.728 | additional-two |
| old2160-completed2160-fullcredit | Installed | 30 | 90 | 55.624 | 49.927–57.490 | 4.07% | 90/90 | 83.045 | 2.943 | 50.593 | 55.630 | additional-two |
| old2160-completed2160-fullcredit | CopiedOriginal | 30 | 90 | 55.549 | 50.035–57.086 | 4.12% | 90/90 | 83.045 | 2.948 | 50.495 | 55.403 | additional-two |
| old2160-completed2160-fullcredit | LookupOnly | 30 | 90 | 46.271 | 40.895–47.296 | 3.87% | 90/90 | 75.940 | 0.338 | 42.164 | 46.098 | additional-two |
| old2160-completed2160-fullcredit | LookupAndFilter | 30 | 90 | 45.130 | 40.281–47.421 | 4.40% | 90/90 | 73.128 | 0.320 | 40.809 | 45.080 | additional-two |
| old2160-completed7840-fullcredit | BeforePR | 30 | 90 | 21.003 | 18.466–21.580 | 4.96% | 66/90 | 61.864 | 3.331 | 18.797 | 21.040 | additional-two |
| old2160-completed7840-fullcredit | Installed | 30 | 90 | 71.174 | 64.580–72.575 | 3.93% | 90/90 | 97.797 | 6.620 | 65.162 | 71.214 | additional-two |
| old2160-completed7840-fullcredit | CopiedOriginal | 30 | 90 | 70.688 | 64.691–73.040 | 3.87% | 90/90 | 97.797 | 6.599 | 65.089 | 71.117 | additional-two |
| old2160-completed7840-fullcredit | LookupOnly | 30 | 90 | 51.502 | 45.689–53.375 | 4.67% | 90/90 | 84.625 | 0.871 | 46.326 | 51.667 | additional-two |
| old2160-completed7840-fullcredit | LookupAndFilter | 30 | 90 | 46.587 | 41.974–47.762 | 4.45% | 90/90 | 73.622 | 0.336 | 42.330 | 46.981 | additional-two |
| grinding-no-closure | BeforePR | 30 | 90 | 0.024 | 0.022–0.031 | 6.86% | 0/90 | 0.020 | 0.000 | 0.025 | 0.024 | original-nine |
| grinding-no-closure | Installed | 30 | 90 | 42.351 | 40.558–42.974 | 1.15% | 90/90 | 42.342 | 0.761 | 41.510 | 42.355 | original-nine |
| grinding-no-closure | CopiedOriginal | 30 | 90 | 42.362 | 41.115–43.229 | 1.12% | 90/90 | 42.342 | 0.763 | 41.785 | 42.428 | original-nine |
| grinding-no-closure | LookupOnly | 30 | 90 | 42.439 | 40.996–43.263 | 1.08% | 90/90 | 43.045 | 0.841 | 41.768 | 42.468 | original-nine |
| grinding-no-closure | LookupAndFilter | 30 | 90 | 41.340 | 39.544–42.830 | 1.35% | 90/90 | 40.226 | 0.664 | 40.415 | 41.349 | original-nine |
| grinding-fullcredit | BeforePR | 30 | 90 | 79.196 | 72.287–80.909 | 2.72% | 90/90 | 226.366 | 16.657 | 75.869 | 79.110 | original-nine |
| grinding-fullcredit | Installed | 30 | 90 | 195.446 | 179.255–198.929 | 2.48% | 90/90 | 287.223 | 7.922 | 187.541 | 195.863 | original-nine |
| grinding-fullcredit | CopiedOriginal | 30 | 90 | 195.075 | 180.120–198.353 | 2.34% | 90/90 | 287.223 | 7.924 | 187.598 | 195.256 | original-nine |
| grinding-fullcredit | LookupOnly | 30 | 90 | 167.947 | 154.814–170.628 | 2.37% | 90/90 | 267.507 | 1.300 | 161.129 | 168.250 | original-nine |
| grinding-fullcredit | LookupAndFilter | 30 | 90 | 167.150 | 153.563–169.862 | 2.47% | 90/90 | 264.688 | 1.146 | 160.212 | 167.904 | original-nine |
