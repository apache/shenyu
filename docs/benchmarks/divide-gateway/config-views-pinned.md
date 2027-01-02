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

# Divide forwarding with separate CPU sets, January 2, 2027

**At 2,500 matched requests/s, both variants delivered nearly the offered rate,
but median scheduled p99 increased from 279 to 513 ms.** At 6,000/s both
variants saturated the single gateway CPU. Fixed-key retention stayed within
a narrow range through 12,800 replacements, at a higher level than upstream.
These results bound costs for this fixture, but do not establish the
[required absence of a forwarding regression](https://github.com/apache/shenyu/issues/8223).

This follows the [January 1 retest](config-views-eligibility.md) and the
[review of the optimized snapshot](https://github.com/apache/shenyu/pull/8351#pullrequestreview-6587234428).
The gateway ran on CPU 0, client on 1–2 and upstream on 3. Each JVM verified its
Linux CPU list. This separates the roles, not the VM from other host activity.

## Forwarding

[All 182 timed samples, selected columns](config-views-pinned.csv). Values are
medians of run metrics, upstream → candidate. Body p95/p99 and scheduled p99
are in ms. Scheduled latency includes waiting to send. The last column gives
the range of **paired** body p99 differences (candidate minus upstream) and
the number positive. Pair by `repeat` within `run` and `updates`; variant order
alternates. There is no outlier trimming or pooling of requests. Ranges are
descriptive, not confidence intervals or equivalence tests.

### Rate checks and earlier tail concerns

| Size / state | Updates | Offered/s | Observed/s | p95 | p99 | Scheduled p99 | Paired p99 Δ; higher |
| --- | ---: | ---: | --- | --- | --- | --- | --- |
| Large matched | 0 | 6000 | 2938.69 → 2902.17 | 75.99 → 75.77 | 100.95 → 102.88 | 5207.65 → 5290.07 | -7.99 to +10.77; 2/4 |
| Large matched | 0 | 2500 | 2499.38 → 2498.43 | 75.39 → 81.26 | 110.45 → 108.79 | 278.75 → 513.36 | -28.35 to +31.85; 3/7 |
| Small no-match | 32 | 500 | 500.12 → 500.11 | 4.60 → 4.27 | 8.04 → 7.38 | 9.27 → 8.08 | -3.72 to +20.58; 3/6 |
| Large cache-hit | 32 | 4000 | 2282.41 → 2414.70 | 99.75 → 87.73 | 122.57 → 108.90 | 3774.95 → 3282.38 | -40.75 to +7.65; 2/6 |

- Matched at 2,500/s: body p99 was higher in three pairs, scheduled p99 in
  four. Scheduled p99 ranged from 200–500 → 130–822 ms. The eighth pair was
  interrupted by the outer command timeout before either load result was
  written. All seven complete pairs are included.
- At 6,000/s, matched rates ranged from 2,517–3,629 → 2,746–3,156/s. At both
  matched rates and 4,000/s cache-hit, median gateway CPU was about one core
  (`cpu_ns_per_request × observed_rate / 1e9`); median client CPU was below
  0.8 cores. The 4,000/s hit case was also overloaded. Its lower median p99
  cannot be interpreted as an improvement at equal delivered throughput.
- At 500/s, the small miss burst did not reproduce a consistent increase.
  Candidate p99 was higher in half the pairs, reaching 27.79 ms versus an
  upstream maximum of 11.09 ms.

### Full matrix at 1,000/s, four active processors per JVM

Small means one selector and one rule. Large means 128 selectors with 128
rules each. Updates replace the same rule halfway through the run. Matched
and no-match disable both match caches. Cache-hit uses a warmed matching URI.

| Size / state | Updates | Offered/s | Observed/s | p95 | p99 | Scheduled p99 | Paired p99 Δ; higher |
| --- | ---: | ---: | --- | --- | --- | --- | --- |
| Small matched | 0 | 1000 | 999.09 → 999.38 | 53.54 → 41.91 | 100.53 → 91.98 | 102.20 → 93.22 | -167.41 to +183.27; 2/4 |
| Small matched | 32 | 1000 | 999.27 → 999.22 | 22.00 → 31.54 | 47.47 → 89.77 | 49.19 → 90.86 | -33.93 to +82.72; 3/4 |
| Large matched | 0 | 1000 | 999.23 → 996.49 | 87.55 → 43.49 | 173.39 → 87.63 | 188.31 → 89.76 | -166.67 to +70.98; 1/4 |
| Large matched | 32 | 1000 | 998.42 → 999.39 | 44.58 → 36.70 | 84.11 → 82.73 | 85.64 → 82.82 | -23.06 to +24.19; 2/4 |
| Small no-match | 0 | 1000 | 999.90 → 1000.03 | 6.79 → 5.51 | 14.78 → 10.47 | 15.96 → 12.16 | -7.05 to +7.10; 2/4 |
| Small no-match | 32 | 1000 | 1000.03 → 1000.04 | 6.04 → 4.28 | 12.39 → 9.68 | 13.26 → 10.50 | -6.38 to +2.30; 1/4 |
| Large no-match | 0 | 1000 | 1000.05 → 1000.04 | 4.82 → 3.56 | 11.55 → 7.22 | 12.40 → 7.36 | -28.69 to -2.01; 0/4 |
| Large no-match | 32 | 1000 | 1000.05 → 999.99 | 4.24 → 4.43 | 7.87 → 10.39 | 8.83 → 11.77 | -1.65 to +4.37; 3/4 |
| Small cache-hit | 0 | 1000 | 999.40 → 999.03 | 14.82 → 14.25 | 22.04 → 24.91 | 22.50 → 25.24 | -8.12 to +114.02; 2/4 |
| Small cache-hit | 32 | 1000 | 999.44 → 999.55 | 12.02 → 16.63 | 21.57 → 35.94 | 22.49 → 36.98 | +1.17 to +24.43; 4/4 |
| Large cache-hit | 0 | 1000 | 998.86 → 999.49 | 11.08 → 42.06 | 19.36 → 87.48 | 19.87 → 89.58 | -135.00 to +137.94; 2/4 |
| Large cache-hit | 32 | 1000 | 999.33 → 999.39 | 13.24 → 12.83 | 23.36 → 24.31 | 24.12 → 24.84 | -9.31 to +13.97; 2/4 |

The small cache-hit burst is the clearest adverse signal: p99 rose in all
four pairs. The large steady cache-hit median also rose, but the paired
differences went in both directions. Most forwarding runs used nearly a full
gateway core despite the lower offered rate. The following control changes
both JVM scheduling and warmup, so it cannot attribute the difference to one
factor or cancel the first result.

### Control at 1,000/s, one active processor per JVM

| Size / state | Updates | Offered/s | Observed/s | p95 | p99 | Scheduled p99 | Paired p99 Δ; higher |
| --- | ---: | ---: | --- | --- | --- | --- | --- |
| Large cache-hit | 0 | 1000 | 999.86 → 999.88 | 5.17 → 5.20 | 7.99 → 8.32 | 8.36 → 8.69 | -4.04 to +77.74; 2/4 |
| Large cache-hit | 32 | 1000 | 999.88 → 999.84 | 4.80 → 4.77 | 7.49 → 7.33 | 7.90 → 7.63 | -10.06 to +0.41; 2/4 |
| Small cache-hit | 0 | 1000 | 999.87 → 999.87 | 5.78 → 7.60 | 10.34 → 15.64 | 10.97 → 17.02 | -27.04 to +90.69; 3/4 |
| Small cache-hit | 32 | 1000 | 999.87 → 999.86 | 7.06 → 6.48 | 15.01 → 12.46 | 15.84 → 13.03 | -12.44 to +105.09; 2/4 |
| Large matched | 0 | 1000 | 999.88 → 999.88 | 4.16 → 4.18 | 6.03 → 5.89 | 6.24 → 6.06 | -0.90 to +0.45; 2/4 |

The small hit burst now splits two pairs each way, including a candidate p99
of 112.50 ms. The large matched control had much less spread (5.58–6.71 →
5.52–6.09 ms). Neither a median alone nor overlapping ranges settle the gate.

## Setup, update and heap costs

The four-processor 1,000/s matrix has 24 samples per size and variant across
states, 12 with bursts. Values are **median [maximum]** over those samples.
Update time sums publication and invalidation; the worker allocation and full
burst time include DTO construction. Visibility measures time to the first
verified post-ack observation, not sync transport. Peak is sampled during load;
retained heap is measured after load and explicit GC.

| Metric | Small: upstream → candidate | Large: upstream → candidate |
| --- | --- | --- |
| Setup ms | 57.13 [94.64] → 56.19 [112.34] | 664.93 [1043.11] → 1001.21 [1352.95] |
| Setup MiB allocated | 1.99 [2.07] → 1.91 [1.99] | 55.09 [55.17] → 100.98 [101.22] |
| 32 updates ms | 2.07 [7.60] → 2.01 [23.69] | 0.78 [4.09] → 2.39 [8.13] |
| Slowest single update ms | 0.97 [6.14] → 0.72 [17.90] | 0.38 [2.91] → 1.20 [4.71] |
| Full burst ms | 2.82 [7.87] → 5.26 [24.45] | 0.89 [4.15] → 2.44 [8.18] |
| Worker KiB per burst | 39.50 [39.50] → 80.75 [80.75] | 117.25 [117.25] → 232.75 [236.05] |
| Visibility ms | 33.15 [78.84] → 23.06 [68.21] | 27.30 [54.65] → 27.91 [43.52] |
| Peak MiB | 226.43 [231.21] → 223.90 [231.31] | 279.97 [335.53] → 282.02 [339.09] |
| Retained MiB | 18.39 [18.69] → 18.39 [18.77] | 29.54 [29.87] → 33.06 [33.34] |

The extra frozen index increases large setup allocation and roughly doubles
worker allocation per burst. Across **all 88 bursts**, including the rate checks
and controls, the largest candidate worker allocation was 241,720 bytes. The
longest candidate burst took 24.45 ms and the longest visibility delay 86.32 ms.
Load-window CPU and allocation per request in the CSV include concurrent
management work; do not add worker bytes to those totals.

### Fixed-key retention on the optimized snapshot

[All 168 observed-GC checkpoints](config-views-pinned-retention.csv). Four
fresh gateways per variant, large configuration with caches enabled. Each ran
200 rounds of 64 replacements of the same rule. A distinct matching URI verified
the final version after each round. All 1,600 probes and upstream counts passed.
The runner requested GC at round zero and every tenth round, outside load timing.

| Post-GC heap, MiB | Initial median | At 6,400 | At 12,800 | All checkpoints, min–max |
| --- | ---: | ---: | ---: | --- |
| Upstream | 28.686 | 28.731 | 28.759 | 28.497–28.823 |
| Candidate | 32.144 | 31.998 | 32.005 | 31.894–32.945 |

The final median was 3.25 MiB higher than upstream. There was no sustained
increase proportional to the number of replacements in this window. This
does not bound growing key sets, held references or larger configurations.

## Reproduce and check

Follow the [build and classpath instructions](README-config-views.md#prerequisites-and-invocation).
Upstream `befaa1b92d09962125e179063a5478af4196e8ee` supplied the 11 baseline
overrides. Candidate production code was `24a08a0aae1e801a6c62126f5370e260451f4e32`.
Both used the same updated harness. Linux x86-64, four AMD EPYC 9254 vCPUs,
OpenJDK 17.0.21.1, PowerShell 7.6.9, 512 MiB heap per JVM, two conditions per
entry, no JFR. From PowerShell on Linux with CPUs 0–3 allowed:

```powershell
$runner = './docs/benchmarks/divide-gateway/run-config-views.ps1'
$pin = @{ GatewayCpuSet='0'; ClientCpuSet='1-2'; UpstreamCpuSet='3' }
& $runner @pin -Sizes 128 -States matched -UpdateCounts 0 -Rates 6000 -Requests 30000 -Warmup 30000 -Repeats 4 -RetentionRounds 200 -RetentionBurst 64
& $runner @pin -Sizes 128 -States matched -UpdateCounts 0 -Rates 2500 -Requests 30000 -Warmup 30000 -Repeats 8
& $runner @pin -Sizes 1 -States no-match -UpdateCounts 32 -Rates 500 -Requests 3000 -Warmup 3000 -Repeats 6
& $runner @pin -Sizes 128 -States cache-hit -UpdateCounts 32 -Rates 4000 -Requests 20000 -Warmup 10000 -Repeats 6
foreach ($state in 'matched','no-match','cache-hit') {
    foreach ($size in 1,128) {
        & $runner @pin -Sizes $size -States $state -Rates 1000 -Requests 8000 -Warmup 12000 -Repeats 4
    }
}
$control = @{ ActiveProcessors=1; Rates=1000; Requests=15000; Warmup=60000; Repeats=4 }
foreach ($size in 128,1) {
    foreach ($count in 0,32) {
        & $runner @pin @control -Sizes $size -States cache-hit -UpdateCounts $count
    }
}
& $runner @pin @control -Sizes 128 -States matched -UpdateCounts 0
```

All 2,304,000 measured responses matched expectations: 2,012,000 forwarded and
292,000 expected misses. Each burst added one upstream visibility probe. All
42 fields per runner row were checked against setup/load JSON and configuration,
including upstream counters and cache checks. The CSV adds the run directory
suffix, warmup and active processor count to selected runner fields. The
retention CSV preserves all columns. SHA-256 with LF endings:

- Timed CSV: `bcd9a908671f7e609ca909f8a5cc1442fa4caa147737925b9edcc9e0410f67f1`
- Retention CSV: `6a66e095e915a39ea41d3e45df4877ed303b07ad80a665644fd0882076181a44`
- `DivideGatewayBenchmark.java`: `cb8fbd9789fe4bc560be34a2a54dcce7f10fca669e8091cb4e515f482a87a9d8`
- `run-config-views.ps1`: `aaceb46c14578d917f229944a31b71194b64be4985e5b2476b78c2a4115b557a`
