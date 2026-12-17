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

# Local HTTP assembly comparison on Linux ARM64

This [#7649](https://github.com/apache/shenyu/issues/7649) validation follows the
[#7650 benchmark contract](https://github.com/apache/shenyu/issues/7650). Admin and both
gateway distributions came from `4969a57aef36f6d9fc34cb565eb8f6cd5d5b967e`.
The results describe one Docker Desktop host and a fast loopback workload.

The [evidence release](https://github.com/208663340/shenyu/releases/tag/shenyu-7649-4969a57ae-evidence-v1)
includes raw k6 samples and summaries for all 41 windows, six JFR recordings and the audit script.
Use [SHA256SUMS.txt](https://github.com/208663340/shenyu/releases/download/shenyu-7649-4969a57ae-evidence-v1/SHA256SUMS.txt)
to verify the five benchmark archives. The separate Admin check below has its own checksum.

## Packaging and readiness

| Metric | Full | Minimal |
| --- | ---: | ---: |
| Compressed archive (bytes) | 137,427,884 | 45,318,132 |
| Docker-reported image size (bytes) | 654,476,224 | 461,023,803 |
| Runtime JARs | 393 | 108 |
| Readiness median (s) | 2.775 | 1.898 |
| Readiness range (s) | 2.606–3.042 | 1.881–2.069 |
| Loaded classes before load, median | 12,787 | 9,481 |
| Idle RSS median (MiB) | 401.55 | 275.83 |

Readiness includes application of the WebSocket snapshot and a successful proxied request.
Each launch used a fresh JVM. The operating system filesystem cache was uncontrolled.
See [package checksums and image IDs](packages.csv) and [all startup samples](startups.csv).

## Functional checks

In a separate run, `admin_both.py` started both gateways against one disposable H2 Admin.
Each gateway passed nine checks. The first request verified initial WebSocket sync.
Eight more probes checked the registered route, an upstream 503 and recovery on the
same path, the old and new paths after a rule update, rule deletion, rule recreation
and selector deletion.

The [Admin evidence](https://github.com/208663340/shenyu/releases/download/shenyu-7649-4969a57ae-evidence-v1/admin-smoke.zip)
([SHA-256](https://github.com/208663340/shenyu/releases/download/shenyu-7649-4969a57ae-evidence-v1/admin-smoke.zip.sha256))
includes the runner, its login helper and the original `report.json`. See
`editions.minimal.checks` and `editions.full.checks` for the two sets of results.

The runner reused the Admin client from `admin_smoke.py`, whose standalone entry point
runs six checks on the minimal gateway. The timed sweep used `benchmark.py`'s
deterministic WebSocket fixture. Its eight checks per launch account for the
`smoke_checks` column in [startups.csv](startups.csv).

## Fixed arrival rate sweep

Linux ARM64 Docker guest, Temurin 17.0.17+10 and k6 1.0.0. The container had six
logical CPUs and a 6 GiB memory limit. Gateway processes used guest CPUs 2–3
and the loopback upstream and k6 used CPUs 4–7. Both gateways used two Netty
workers, HTTP connection reuse, 512 MiB initial heap, a 1,024 MiB maximum heap
and a 256 MiB direct memory limit. Both used the same HTTP and WebSocket
configuration, the same Divide route and the default 16 connections and 32
pending acquisitions. Each gateway served the same 256-byte HTTP/1.1 body.

Three pairs alternated launch order. Each run used a 30-second warmup and 15 seconds
at each offered rate, with 128 preallocated and maximum VUs. All direct-upstream
controls and warmups passed. The limits were P99 below 100 ms, response
status/body mismatch rate below 0.1%, and zero dropped iterations. The 41
recorded windows include five direct controls, six warmups and 30 gateway load
points. Raw k6 counts matched the summaries and all windows passed timing validation.

| Offered requests/s | Full passes | Minimal passes |
| ---: | ---: | ---: |
| 200 | 3/3 | 3/3 |
| 1,000 | 3/3 | 2/3 |
| 2,000 | 2/3 | 3/3 |
| 3,500 | 2/3 | 2/3 |
| 5,000 | 1/3 | 1/3 |

The table below uses the two matched pairs in which both assemblies passed
at 2,000 requests/s. The third full run failed at this rate and is retained in
[the per-window data](rounds.csv).

| Metric at matched throughput, median | Full | Minimal |
| --- | ---: | ---: |
| Successful requests/s | 1,999.82 | 1,999.98 |
| P50 (ms) | 0.263 | 0.221 |
| P95 (ms) | 0.882 | 0.447 |
| P99 (ms) | 3.472 | 1.470 |
| CPU (% of one logical CPU) | 30.91 | 24.32 |
| Peak sampled RSS (MiB) | 607.25 | 550.56 |

Seven of the eight failed gateway windows logged pool rejections before Divide logged
breaker refusals. The remaining failure began with breaker refusals after the preceding
load window failed. See [#8616](https://github.com/apache/shenyu/pull/8616) for the
related handling of local pool rejection. The Java gateway code and default timeout,
retry and breaker behavior remained at the tested revision. Higher-rate results varied
by repetition, so this run does not establish a sustained throughput gain.

For the packaging, image and benchmark commands, see [the distribution guide](../../minimal-http.md).
To reproduce the sweep with the same CPU placement in a matching Linux container, run
the existing benchmark with the extracted packages and these options:

```sh
VUS=128 taskset -c 4-7 python script/performance/minimal-http/benchmark.py \
  --minimal /artifacts/minimal --full /artifacts/full \
  --cpu-affinity 2 3 --runs 3 --rates 200 1000 2000 3500 5000 \
  --duration 15 --warmup 30 --idle 8 --p99-ms 100 --jfr --output /tmp/http-assembly-comparison
```

The packaging build skipped Java test execution. The repository's Python harness suite
passed 18 tests. The performance run used extracted packages under one JDK container
while the separately built comparison images supplied Docker image-size measurements.
