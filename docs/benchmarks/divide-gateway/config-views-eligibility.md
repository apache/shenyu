<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements. See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License. You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Divide retest: path eligibility on frozen selector snapshots

**Cache churn allocated 26.6% less per request than the previous PR version.**
The median fell from 154,882 to 113,688 B across three alternating pairs.
Both p95 and p99 fell in every pair. This does not establish the broader
[forwarding acceptance criterion](https://github.com/apache/shenyu/issues/8223):
CPU time did not consistently improve, and miss and warm-hit tails varied.

The previous implementation checked the entire selector bucket separately
on selector and rule refills. The frozen snapshot now records eligibility once
per publication. It still covers nonmatching and unindexed selectors. Mutable
legacy selectors and the selected rule bucket are still checked on demand.
The results below are independent of the [earlier measurements](config-views-refill.md).

## January 1, 2027 results

Each cell shows reference → optimized, using the median of run-level metrics.
The first row compares directly with PR head `c258117aaa`. Every other row
compares with upstream `befaa1b92d`. Rows 1–6 have three runs per variant;
the last two are a separate four-pair control, not pooled with the first miss
run. Burst means 32 replacements. Latencies are ms to complete the body;
scheduled p99 includes waiting to send. [All 52 samples, selected columns](config-views-eligibility.csv).

| Workload | Offered/s | Observed/s | p95 | p99 | Scheduled p99 | Allocated B/request |
| --- | ---: | --- | --- | --- | --- | --- |
| Churn burst vs previous PR | 2,000 | 1,997.56 → 1,998.34 | 69.54 → 44.67 | 96.55 → 72.27 | 104.90 → 78.82 | 154,881.56 → 113,687.95 |
| Churn burst vs upstream | 2,000 | 1,998.41 → 1,996.36 | 77.31 → 60.13 | 117.19 → 115.53 | 152.11 → 145.71 | 135,328.76 → 113,754.39 |
| Selector miss burst | 500 | 500.12 → 500.11 | 1.31 → 1.58 | 2.95 → 3.37 | 3.25 → 3.93 | 9,374.74 → 9,347.95 |
| Cache hit burst | 4,000 | 3,998.07 → 3,998.08 | 20.07 → 25.28 | 33.90 → 42.41 | 42.66 → 47.85 | 26,212.39 → 25,830.21 |
| Matched steady | 10,000 | 9,989.20 → 9,992.09 | 21.35 → 19.87 | 38.42 → 28.87 | 317.33 → 411.72 | 90,814.90 → 90,882.94 |
| Matched steady | 14,000 | 9,530.69 → 10,323.63 | 22.78 → 22.26 | 30.45 → 31.38 | 2,003.58 → 1,526.45 | 90,809.47 → 91,080.70 |
| Selector miss control, steady | 500 | 500.12 → 500.12 | 1.65 → 1.88 | 3.57 → 4.02 | 4.14 → 4.60 | 9,314.08 → 9,331.76 |
| Selector miss control, burst | 500 | 500.11 → 500.11 | 1.97 → 1.51 | 3.68 → 3.36 | 4.20 → 3.64 | 9,340.78 → 9,364.17 |

- **Costs moved to publication.** Direct churn comparison: allocation ranges
  were 154,467–154,897 → 113,619–113,702 B/request. Median setup allocation
  rose from 99.89 to 100.97 MiB. Median CPU per request rose from 1,040 to
  1,103 µs, and summed update time from 1.58 to 2.35 ms. These rule-only
  updates do not rebuild selector snapshots. Load-window metrics include probes
  and update work. Compared separately with upstream, median churn allocation
  fell 15.9%, but setup allocation was 55.09 → 100.94 MiB and post-GC heap
  after load was 30.18 → 33.62 MiB. The [January 2 comparison](config-views-pinned.md)
  subsequently reran the retention experiment on the optimized snapshot.
- **Tails remain inconclusive.** Small misses disable both match caches. The
  first burst had higher candidate p95 in two of three pairs. The four-pair
  control ran steady then burst, alternating variant order within each group.
  Candidate p95 was higher in three steady pairs but lower in three burst pairs.
  These runs do not isolate an update penalty. Warm-hit p99 ranges overlapped
  (32.28–54.48 → 36.44–42.85 ms), but the candidate median was higher.
- **Shared-host limit.** At 10,000/s the scheduled p99 median rose even as
  body p99 fell. At 14,000/s all six runs fell behind. The client, gateway and
  upstream shared four CPUs without pinning; this is not isolated gateway capacity.

## Reproduction and verification

Use the [PowerShell 7 benchmark prerequisites](README-config-views.md#prerequisites-and-invocation).
The candidate was the working tree on `c258117aaaa0938b4d3b3a77b0e6549631d49f80`
with the `AbstractShenyuPlugin`, `BaseDataCache`, `SelectorSnapshot` and new
`MatchCacheEligibility` changes. The 13 production source hashes matched the
local tree after LF normalization. SHA-256 of the manifest's production entries
sorted by path, each `UPPERCASE_SHA256`, two spaces, path and LF:
`2ef748bab44e233bba583a66f29308e0c0c04acb86fa625a93c9d8ea01406213`.

The runner used the updated source list with no CPU pinning.
The direct comparison used a temporary copy with `$baseline` set to the previous
PR SHA and the runner manifest path pointing to that copy. `DtoSnapshots` was
unchanged from that SHA. All other runs used the default baseline. The 11 Java
source overrides were verified against their baseline Git blobs. All samples
used OpenJDK 17, separate JVMs, 512 MiB heaps, four active processors, two
conditions per entry and no JFR. Run from PowerShell at the repository root:

```powershell
$runner = './docs/benchmarks/divide-gateway/run-config-views.ps1'
# Run this first case with the temporary copy as well as the default runner.
& $runner -Sizes 128 -States cache-churn -UpdateCounts 32 -Rates 2000 -Requests 10000 -Warmup 5000
& $runner -Sizes 1 -States no-match -UpdateCounts 32 -Rates 500 -Requests 3000 -Warmup 3000
& $runner -Sizes 128 -States cache-hit -UpdateCounts 32 -Rates 4000 -Requests 20000 -Warmup 10000
& $runner -Sizes 128 -States matched -UpdateCounts 0 -Rates 10000,14000 -Requests 60000 -Warmup 30000
& $runner -Sizes 1 -States no-match -UpdateCounts 0,32 -Rates 500 -Requests 3000 -Warmup 3000 -Repeats 4
```

All 1,026,000 measured responses matched expectations (960,000 forwarded and
66,000 expected misses). All 32 bursts passed version checks. Upstream counts
included one additional matching visibility probe per burst. All 41 fields in
each runner CSV row were checked against setup/load JSON and run configuration,
including cache observations, response counts and GC checks. Group by `run`,
`offered_rate`, `updates` and `variant` before taking medians. The CSV SHA-256
with LF endings is `e95b31db39afbb705522bde90c8df9afeba44e8ba6e3695b6777dbe4de5caa34`.
