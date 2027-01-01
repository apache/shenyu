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

# Divide HTTP results for read-only configuration views

Historical measurement of production commit `85e4a0235b`, before the January 1
retired match-cache holder. These results do not validate the revised request
path. The original CSV and statistics below are preserved.

At **500 offered requests/s**, both variants returned the expected response to every
request. All six steady workloads had lower median p99 with the change. The four
steady workloads that forward upstream also had equal or lower median p95 at the
precision shown. The clearest cost was installing and retaining the second copy
of a large configuration. During updates, the small selector-miss workload also
showed a higher p95 in every repeat. Three runs at one rate give limited evidence
for [issue #8223](https://github.com/apache/shenyu/issues/8223). They do not
establish equal capacity or rule out regressions under other loads.

## How to reproduce the comparison

Use the [build and run instructions](README-config-views.md#prerequisites-and-invocation)
from the checkout containing this report. The [72 raw samples](config-views-results.csv)
come from run `config-views-20261231-040808-15016c66` on December 31, 2026 (UTC).

- The baseline uses the nine production overrides from `befaa1b92d09962125e179063a5478af4196e8ee`.
  The candidate uses the merged production sources in `85e4a0235ba7a248388b2a8eeb4bad0de93591f0`.
  Both variants use the same harness and dependencies. The benchmark ran before
  the merge commit was recorded. Its Git tree and the two harness files were
  checked against the measurement workspace.
- The cloud host exposed four logical CPUs and 7.7 GiB RAM on Ubuntu 24.04.5
  x86-64, with OpenJDK 17.0.21.1, Maven 3.6.3 via the wrapper and PowerShell 7.6.9.
  Each JVM used a 512 MiB fixed heap and four active processors. JFR was off.
- Each fresh gateway handled 3,000 warmup requests and 3,000 measured requests
  over about six seconds. The two configurations had one selector with one rule
  and 128 selectors with 128 rules each (16,384 rules). Each entry had two path
  conditions. The client, gateway and loopback upstream ran in separate JVMs.
- Each combination of size, state and update count ran three times per variant,
  alternating which variant ran first. The tables show **baseline → change**.
  Each value is the median of the run-level metric. Brackets give the minimum
  and maximum across runs. No samples were excluded or pooled into a single
  latency distribution.

The CSV matches the cloud export byte for byte (SHA-256 with LF line endings
`d3bdb87acb5eb7a44e350edb04ead9bafa0dc900698c149d855b8b860c8e847f`).
Each row was checked against its load and setup JSON files. To recalculate a
row below, group the CSV by `selectors`, `state`, `updates` and `variant`, then take
the middle of the three values in each column before rounding.

## Correctness and request latency

The 216,000 measured responses comprised 144,000 forwarded HTTP 200 responses
and 72,000 expected HTTP 404 responses. All had the expected body. The upstream
count was 144,036, including one matching probe per burst. All 24 cache-hit
samples verified positive selector and rule hits before timing. All 36 bursts
passed both the first post-acknowledgement and final version checks, including
the 12 cache-hit bursts.

Times are milliseconds to complete the response body. Scheduled p99 includes
waiting for the client to send the request. The CSV also contains scheduled p95.

| Selectors | State | Updates | p95 [range] | p99 [range] | Scheduled p99 |
| ---: | --- | ---: | --- | --- | --- |
| 1 | matched | 0 | 6.17 [5.51–6.82] → 5.32 [5.16–5.38] | 9.41 [9.17–12.79] → 7.76 [6.96–9.26] | 9.82 → 8.53 |
| 1 | no-match | 0 | 1.39 [1.21–1.46] → 1.50 [1.39–6.11] | 3.19 [2.96–4.06] → 3.16 [2.89–12.87] | 3.47 → 3.55 |
| 1 | cache-hit | 0 | 5.12 [4.66–7.36] → 5.00 [4.74–5.48] | 10.38 [8.66–11.78] → 7.65 [6.82–11.78] | 11.27 → 8.64 |
| 128 | matched | 0 | 4.42 [4.36–4.80] → 3.71 [3.53–4.21] | 6.43 [5.68–10.92] → 5.18 [5.11–6.22] | 6.67 → 5.40 |
| 128 | no-match | 0 | 1.02 [0.96–1.04] → 1.06 [1.02–1.26] | 2.36 [2.15–2.69] → 1.93 [1.83–3.04] | 2.57 → 2.18 |
| 128 | cache-hit | 0 | 3.75 [3.58–4.21] → 3.75 [3.43–3.80] | 5.70 [5.13–6.20] → 5.52 [5.14–5.68] | 5.85 → 5.70 |
| 1 | matched | 32 | 5.16 [4.78–5.20] → 5.17 [4.51–6.54] | 7.55 [6.88–7.64] → 9.03 [6.47–10.39] | 7.93 → 9.70 |
| 1 | no-match | 32 | 1.48 [1.46–1.56] → 1.76 [1.60–2.06] | 3.18 [3.02–3.18] → 3.70 [3.13–4.71] | 3.46 → 4.36 |
| 1 | cache-hit | 32 | 3.87 [3.84–4.66] → 3.73 [3.64–3.82] | 5.55 [5.31–6.66] → 5.40 [4.97–5.41] | 5.81 → 5.48 |
| 128 | matched | 32 | 4.14 [3.82–4.82] → 4.16 [3.56–4.42] | 6.91 [5.55–6.95] → 5.73 [5.08–5.91] | 7.23 → 5.98 |
| 128 | no-match | 32 | 1.20 [1.04–1.88] → 1.41 [1.22–1.51] | 2.42 [2.38–3.60] → 3.27 [2.78–3.78] | 2.64 → 3.41 |
| 128 | cache-hit | 32 | 4.84 [3.65–4.90] → 4.29 [3.57–4.66] | 7.12 [5.13–7.30] → 5.96 [5.17–6.15] | 7.29 → 6.38 |

The small steady miss had one high candidate p99 (12.87 ms). Under a burst,
the small miss p95 ranges separated (1.46–1.56 vs 1.60–2.06 ms), while the
scheduled p95 ranges overlapped. The large miss median p99 rose from 2.42 to
3.27 ms and the small matched burst from 7.55 to 9.03 ms. Both p99 ranges
overlapped. Range overlap is descriptive and cannot prove equivalence. Longer
runs across offered rates would help separate these effects from run variability.

## Throughput and gateway costs

The observed rates across all runs were 499.75–500.13 requests/s. CPU is process
CPU time in ms per measured request. Allocation is bytes per measured request
across live gateway threads. Burst rows include the control and probe work.

| Selectors | State | Updates | Requests/s | CPU ms/req | Bytes/req | Sampled peak MiB |
| ---: | --- | ---: | --- | --- | --- | --- |
| 1 | matched | 0 | 499.92 → 499.93 | 2.117 → 1.933 | 27197 → 27182 | 102.3 → 101.4 |
| 1 | no-match | 0 | 500.12 → 500.12 | 0.893 → 0.937 | 9311 → 9328 | 47.9 → 47.9 |
| 1 | cache-hit | 0 | 499.93 → 499.91 | 1.853 → 1.790 | 27139 → 26897 | 103.4 → 101.4 |
| 128 | matched | 0 | 499.92 → 499.87 | 1.557 → 1.460 | 92249 → 92271 | 298.3 → 302.0 |
| 128 | no-match | 0 | 500.09 → 500.09 | 0.950 → 0.963 | 32577 → 32611 | 124.7 → 128.2 |
| 128 | cache-hit | 0 | 499.92 → 499.92 | 1.690 → 1.710 | 27025 → 26695 | 111.3 → 115.0 |
| 1 | matched | 32 | 499.90 → 499.93 | 1.947 → 1.893 | 27488 → 27180 | 102.3 → 102.3 |
| 1 | no-match | 32 | 500.10 → 500.09 | 1.007 → 1.043 | 9372 → 9370 | 49.9 → 48.9 |
| 1 | cache-hit | 32 | 499.92 → 499.91 | 1.900 → 1.757 | 27098 → 26916 | 102.4 → 101.5 |
| 128 | matched | 32 | 499.90 → 499.90 | 1.693 → 1.607 | 92242 → 92347 | 298.4 → 300.9 |
| 128 | no-match | 32 | 500.10 → 500.12 | 0.990 → 0.887 | 32703 → 32819 | 124.7 → 129.6 |
| 128 | cache-hit | 32 | 499.91 → 499.91 | 1.863 → 1.907 | 27104 → 26966 | 112.3 → 113.7 |

Steady CPU ranges overlapped in every workload. The change in median allocation
across all 12 comparisons ranged from −1.22% to +0.36%. The largest increase
was the large miss with updates (32,703 → 32,819 bytes/request). Its candidate
range was 32,763–35,291 vs 32,679–32,717 for the baseline. The measurements
cannot isolate allocation for an individual publication.

## Setup and heap

These medians and ranges combine 18 runs per size and variant. Setup includes
building the DTOs and handles and publishing the configuration. The 10 ms heap
sampler covers the load window only. Retained heap is measured after an observed
explicit GC outside that window. The CSV records the setup heap endpoints
separately. There were no timed GCs and one setup GC (12 ms, large candidate,
steady no-match, repeat 0).

| Metric | 1 selector × 1 rule | 128 selectors × 128 rules |
| --- | --- | --- |
| Installation time (ms) | 26.20 [18.89–36.02] → 24.47 [18.99–39.02] | 202.03 [164.62–258.92] → 267.19 [190.58–344.49] |
| Installation CPU (ms) | 60.00 [40.00–80.00] → 60.00 [40.00–90.00] | 640.00 [530.00–850.00] → 860.00 [610.00–1030.00] |
| Installation allocation (MiB) | 1.96 [1.96–2.04] → 1.92 [1.92–1.92] | 55.05 [54.87–55.06] → 97.14 [96.55–97.31] |
| Sampled peak during load (MiB) | 101.81 [47.91–104.38] → 101.36 [46.93–102.37] | 124.72 [110.19–299.45] → 128.34 [112.78–302.05] |
| Retained before load (MiB) | 18.33 [17.89–19.37] → 18.39 [17.84–19.44] | 29.26 [28.70–29.45] → 32.85 [32.19–34.05] |
| Retained after load (MiB) | 18.36 [17.91–18.95] → 18.38 [17.84–18.95] | 29.28 [28.72–30.42] → 32.95 [32.21–33.63] |

For the large configuration, median setup took 65.16 ms longer and allocated
42.09 MiB more. Median retained heap after load rose by 3.67 MiB. The similar
before/after levels within each variant place most of the observed retained
cost before load. A single short burst cannot bound long-term retention.

## Publication and visibility

At the midpoint, the gateway replaced the same rule 32 times, invalidating the
Divide rule cache after each publication. All times below are milliseconds.
The publication total sums the 32 writes and invalidations. The full burst
also includes DTO construction. Visibility runs from the end of the last
invalidation to Divide observing `v32` on the first matching probe after the
burst acknowledgement. It includes scheduling and the control round trip.

| Selectors | State | Publication total | Full burst | First verified observation [range] |
| ---: | --- | --- | --- | --- |
| 1 | matched | 0.456 → 0.699 | 0.870 → 1.083 | 10.21 [8.24–10.47] → 10.93 [10.15–11.00] |
| 1 | no-match | 0.456 → 0.911 | 0.805 → 1.319 | 12.69 [8.39–25.33] → 9.37 [8.22–10.20] |
| 1 | cache-hit | 0.590 → 0.825 | 0.853 → 1.231 | 14.08 [9.09–17.10] → 9.83 [7.87–17.02] |
| 128 | matched | 0.484 → 1.093 | 0.527 → 1.167 | 10.94 [7.74–12.38] → 17.49 [13.59–17.88] |
| 128 | no-match | 0.661 → 0.678 | 0.733 → 0.748 | 16.44 [9.27–22.06] → 8.35 [8.34–11.92] |
| 128 | cache-hit | 0.523 → 1.003 | 0.574 → 1.091 | 11.80 [11.27–19.06] → 14.47 [11.58–16.63] |

Across all bursts the largest single publication plus invalidation took
0.488 ms on the baseline and 0.353 ms on the candidate. The longest full
candidate burst took 1.482 ms. These are observed maxima for this fixture.
The probes cover local publication and explicit invalidation. They do not
measure Admin sync, each intermediate version or incremental changes to rule
priority.

An earlier run against `548bec1f9` failed its first warm-cache visibility check.
The new baseline includes [generation-keyed matches](https://github.com/apache/shenyu/pull/9491).
The harness also changed warmup and verification. The failure did not recur
in this matrix, which cannot isolate the cause of the earlier failure.
