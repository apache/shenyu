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

# Divide forwarding after match-cache holder retirement

This report covers `c258117aaa`, **before** moving selector eligibility to
publication. See the [separate retest](config-views-eligibility.md) for that change.

**The [no-regression gate](https://github.com/apache/shenyu/issues/8223) remains open.**
On January 1, 2027, both variants approached 10,000 requests/s on the same
four-CPU host and fell behind at 14,000. The shorter 6,000 requests/s run
showed a throughput loss that did not repeat with more warmup and a longer
measurement. With a different path on every request, the candidate allocated
about 19 KiB more per request in all three pairs. The [previous report](config-views-results.md)
measured a different request path and is not pooled with these results.

## Forwarding and saturation

Baseline `befaa1b92d09962125e179063a5478af4196e8ee` → candidate
`c258117aaaa0938b4d3b3a77b0e6549631d49f80`. Each entry is the median of
three separate runs per variant, not a percentile of pooled requests. The
[per-run data](config-views-refill.csv) include every sample. Each gateway
started fresh. Pair order was baseline first, change first, baseline first.

These requests matched the last route among 128 selectors × 128 rules, with
both match caches disabled and no updates. Latencies are milliseconds to
complete the body. Scheduled p99 also counts time waiting to send.

| Warmup / measured | Offered/s | Observed/s | p95 | p99 | Scheduled p99 |
| --- | ---: | --- | --- | --- | --- |
| 10k / 20k | 1,000 | 999.92 → 999.92 | 4.55 → 4.04 | 8.85 → 6.74 | 9.57 → 6.97 |
| 10k / 20k | 2,000 | 1,999.57 → 1,999.60 | 10.60 → 6.35 | 25.30 → 11.68 | 26.76 → 12.36 |
| 10k / 20k | 4,000 | 3,998.13 → 3,998.15 | 26.14 → 27.64 | 40.10 → 46.36 | 57.96 → 68.61 |
| 10k / 20k | 6,000 | 5,981.28 → 5,288.02 | 35.50 → 42.54 | 52.28 → 58.36 | 257.87 → 510.80 |
| 30k / 60k | 6,000 | 5,998.53 → 5,998.43 | 12.28 → 11.98 | 22.78 → 21.68 | 29.57 → 44.20 |
| 30k / 60k | 10,000 | 9,993.52 → 9,993.74 | 19.42 → 19.52 | 27.46 → 28.41 | 260.44 → 360.07 |
| 30k / 60k | 14,000 | 10,805.90 → 11,401.65 | 22.43 → 20.00 | 31.98 → 28.87 | 1,269.07 → 977.57 |

- At 6,000/s with 10k warmup, p99 ranges were disjoint (51.58–54.32 →
  56.10–77.81 ms). The candidate fell behind twice (5,288 and 4,555/s),
  then reached 5,988/s. With 30k warmup the ranges overlapped (22.22–31.18
  → 21.07–26.10 ms). Both warmup and measurement length changed; this does
  not isolate a cause or invalidate the short result.
- At 10,000/s, all three candidate p99s exceeded their paired baselines.
  One candidate run achieved only 9,544.84/s with 732.56 ms scheduled p99.
  At 14,000/s **all six** runs fell short: 8,651–11,511 → 9,777–12,543/s.
  Scheduled p99 ranged from 911 to 2,640 ms across the six runs. A higher
  median here does not establish a capacity improvement.
- Gateway CPU time divided by load elapsed time at 14,000/s was approximately
  1.97–2.24 cores across variants; the client used 0.91–1.17 more. Upstream
  CPU was not measured. The three JVMs shared CPUs 0–3 without affinity.
  This is saturation of the loopback fixture, not an isolated gateway limit.

## Updates, misses and cache refills

Each burst replaced the same rule 32 times. `Update` sums publication and
invalidation; `Visible` includes the first post-ack probe round trip up to
observation by Divide. All times are medians in ms.

| Workload | Offered/s | p95 | p99 | Scheduled p99 | Update | Visible |
| --- | ---: | --- | --- | --- | --- | --- |
| 1 × 1 selector miss | 500 | 1.38 → 1.12 | 3.31 → 3.06 | 3.47 → 3.26 | 0.57 → 0.97 | 9.30 → 13.17 |
| 128 × 128 cache hit | 4,000 | 36.07 → 23.86 | 53.32 → 38.67 | 105.81 → 60.61 | 0.69 → 4.84 | 54.96 → 71.73 |
| 128 × 128 cache churn | 2,000 | 44.72 → 59.27 | 74.13 → 93.02 | 80.63 → 109.37 | 0.41 → 0.76 | 59.38 → 32.89 |

The small miss p95 pairs were 1.432 → 1.125, 0.999 → 1.082 and 1.378 →
1.814 ms. Unlike the earlier run, ranges overlap, but two pairs were slower.
The miss workload disables caching, so removing a cache-store lock cannot by
itself explain the difference. Cache-hit results also varied widely: baseline
p99 spanned 42.48–155.56 ms. Its lower candidate median does not remove the
higher update cost.

With churn, the gateway allocated 135,204–135,505 → 154,431–154,831 bytes
per request (median +19,581 B). This includes burst and probe work. In
`AbstractShenyuPlugin`, `defaultMatchSelector` checks the entire selector set
for path-only eligibility. On a published rule refill `defaultMatchRule` checks
it again because the published rule key lacks a selector ID. This extra scan
is a candidate for profiling, not a measured attribution. It does not run in
the cache-disabled forwarding sweep. Dropping the check without preserving
eligibility would risk incorrect rule hits.

## Installation and retained heap

In the 30k / 60k matched run at 10,000/s, median setup elapsed time was
167.77 → 231.53 ms and setup allocation was 55.05 → 99.43 MiB. Setup includes
fixture construction and publication, not Admin persistence or transport.
Post-load heap after GC was 29.92 → 33.56 MiB.

The [separate retention experiment](config-views-retention.csv) started six
fresh gateways with the large cache-hit configuration. Each performed 200
batches of 64 replacements of one rule, with a unique HTTP version probe per
batch. All 1,200 probes and upstream counts matched; all 126 checkpoints
observed GC. Values below are median MiB [min–max] after GC.

| Replacements per JVM | Baseline | Change |
| ---: | --- | --- |
| 0 | 28.47 [28.45–28.79] | 31.98 [31.97–32.26] |
| 6,400 | 28.83 [28.52–29.51] | 32.02 [32.00–32.30] |
| 12,800 | 28.55 [28.54–28.86] | 32.02 [32.01–32.31] |

The final median gap was about 3.48 MiB. Each candidate finished within
56 KiB of its own starting value. Some intermediate checkpoints were higher.
This bounds the observation to a fixed key and workload, not arbitrary key
growth, long-lived readers, or a production soak.

## Reproduction and data checks

Use the [benchmark build instructions](README-config-views.md#prerequisites-and-invocation)
at the candidate commit. The host exposed 7.7 GiB RAM and four logical CPUs;
OpenJDK 17.0.21.1 and PowerShell 7.6.9 ran with the default 512 MiB fixed Java
heaps, two conditions per entry and no JFR. Run from PowerShell 7 at the root:

```powershell
$runner = './docs/benchmarks/divide-gateway/run-config-views.ps1'
& $runner -Sizes 128 -States matched -UpdateCounts 0 -Warmup 10000 -Requests 20000 -Rates 1000,2000,4000
& $runner -Sizes 1 -States no-match -UpdateCounts 32 -Warmup 3000 -Requests 3000 -Rates 500
& $runner -Sizes 128 -States cache-churn -UpdateCounts 32 -Warmup 5000 -Requests 10000 -Rates 2000
& $runner -Sizes 128 -States matched -UpdateCounts 0 -Warmup 10000 -Requests 20000 -Rates 6000
& $runner -Sizes 128 -States cache-hit -UpdateCounts 32 -Warmup 10000 -Requests 20000 -Rates 4000 -RetentionRounds 200 -RetentionBurst 64
foreach ($rate in 6000,10000,14000) {
    & $runner -Sizes 128 -States matched -UpdateCounts 0 -Warmup 30000 -Requests 60000 -Rates $rate
}
```

The 60 timed samples returned 1,740,000 expected forwarded responses and
18,000 expected 404s, with zero errors. Upstream counts included one additional
probe per burst. All 18 bursts verified the final version on the first
post-ack request and again after load. All 12 cached samples verified positive
hits before timing; the six churn samples also verified evaluation on a new path.

All 41 fields per timed row were checked against the manifests, setup and
load JSON, including sample order, source and dependency hashes, counts and
GC observations. The timed CSV contains selected columns, not the raw logs;
`run` is the suffix of the runner's `config-views-` directory. Group by
`state`, `selectors`, `updates`, `offered_rate`, `warmup`, `requests` and
`variant` before taking medians. The retention CSV matches the complete
runner export. SHA-256 with LF endings:

```text
56ab35b566c6529ac23ff6cf69226d90ca1c42c91c07ef69ae8ead9740760ce6  config-views-refill.csv
ef103c279360258c112437ac9f2a2e09c73c68839d7d8a4ee603732b80e69a67  config-views-retention.csv
```
