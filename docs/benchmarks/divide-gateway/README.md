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

# Divide gateway HTTP benchmark

This harness sends real HTTP/1.1 requests through the production gateway data
plane: Reactor Netty server -> Spring WebFlux adapter -> ShenyuWebHandler ->
GlobalPlugin -> DividePlugin (including selector matching) -> URIPlugin ->
NettyHttpClientPlugin -> ResponsePlugin/NettyClientMessageWriter -> HTTP client.
Upstreams, each gateway variant and the load generator run in separate JVMs.
Gateway allocation/CPU/GC counters therefore exclude upstream and client work.

Configuration is installed through BaseDataCache and UpstreamCacheManager;
this controlled loopback test does not start the admin service or data-sync
transports. Optional authentication, logging and business plugins are absent.
It measures the complete HTTP proxy path, not production capacity or control
plane synchronization.

## Reproduce on Windows / JDK 17

From the repository root (the repository's Maven wrapper is required):

```powershell
$env:JAVA_HOME = 'C:\Users\yangj\.jdks\ms-17.0.18'
./mvnw.cmd -Pdivide-gateway-benchmark -pl shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide -am install '-DskipTests' '-Dmaven.javadoc.skip=true' '-Djacoco.skip=true' '-Drat.skip=true'
./mvnw.cmd -Pdivide-gateway-benchmark -pl shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide dependency:build-classpath '-Dmdep.outputFile=target/gateway-classpath.txt'
./docs/benchmarks/divide-gateway/run.ps1 -Smoke
./docs/benchmarks/divide-gateway/run.ps1 -SkipVerify
./docs/benchmarks/divide-gateway/run.ps1 -Profile -Samples 1 -Requests 1000 -Rate 500 -SkipVerify
```

`-Smoke` runs both variants on one target, then performs the complete HTTP
correctness scenario. The matrix defaults to three samples, 2,000 requests per
sample and 500 requests/s. `-SkipVerify` avoids rerunning correctness after the
already-passing smoke verification. Each run writes raw JSON, CSV, environment
and process logs to the Divide module's `target/gateway-<timestamp>/` directory.
Profiling runs also dump each gateway's JFR recording before stopping only the
processes started by the script. No externally running service is stopped.
The harness binds only to loopback and uses automatically assigned ports.

## Matching cache comparison

Build the gateway and generate the classpath as above. If offline Maven cannot
resolve the dependency plugin prefix, use the pinned goal:

```powershell
./mvnw.cmd -o -Pdivide-gateway-benchmark -pl :shenyu-plugin-divide org.apache.maven.plugins:maven-dependency-plugin:3.6.1:build-classpath '-Dmdep.outputFile=target/gateway-classpath.txt'
./docs/benchmarks/divide-gateway/run-matching.ps1 -Sizes 100 -Samples 1 -Requests 200 -Rate 100
./docs/benchmarks/divide-gateway/run-matching.ps1
```

The fixture keeps one loopback upstream and one custom-flow selector. It
generates 100, 1,000 and 10,000 URI-condition and header rules using deterministic
IDs, alternates requests with and without a tenant header on the same path,
and checks the selected rule and response body for every warmup and measured
request. At each size only the selector/rule cache setting changes between
paired runs. Alternating cache order reduces systematic process-start bias.
The direct-upstream control uses the same target rate and response size.

Use `-UriMode` to vary only the URI condition on each rule, including the
fallback. The selector still checks `/test` for equality. The request path,
tenant sequence and expected rules stay fixed across modes.

| Mode | Rule operator | Value |
| --- | --- | --- |
| `exact` (default) | `=` | `/test` |
| `prefix` | `startsWith` | `/te` |
| `regex` | `regex` | `^/te[a-z]{2}$` |
| `pathPattern` | `pathPattern` | `/te??` |

For example, run `./docs/benchmarks/divide-gateway/run-matching.ps1 -UriMode regex -MixedConditions`.
The summary CSV, per-run JSON and environment file record the mode.
Every rule uses the same matching expression, so this compares repeated
successful URI checks.
It does not measure misses or the cost of many distinct patterns.

To require both a tenant header and a query parameter, add `-MixedConditions`:

```powershell
./docs/benchmarks/divide-gateway/run-matching.ps1 -MixedConditions -Sizes 100,1000,10000 -Samples 1 -Requests 400 -Rate 100
```

For each tenant, four requests use the same `/test` path. Matching
`X-Benchmark-Tenant` and `tenant` values must select that tenant's rule.
A mismatched query value, a query alone and a header alone must each select
`fallback`. Only the first request in each group should match a tenant.
The direct control still sends plain requests. The configured rule count
includes the fallback. A short sample visits only a subset of the tenants.
Each group advances by 97 tenants, or by one if the tenant count is a
multiple of 97. For example, with 98 rules (97 tenants and one fallback),
194 header-only requests or 388 mixed requests cover all 97 tenant rules.
Run one mixed cycle with both cache settings:

```powershell
./docs/benchmarks/divide-gateway/run-matching.ps1 -MixedConditions -Sizes 98 -Samples 1 -Requests 388 -Rate 100
```

Raw per-request CSV, per-run JSON, process logs and the summary CSV are saved
under the Divide module's `target/matching-<timestamp>/` directory. The
summary includes successful throughput, response and scheduled P99, errors,
gateway process CPU and estimated gateway allocation per request. The latter
is a JVM thread-allocation-counter delta, and includes gateway work beyond
route matching. This short comparison is a smoke baseline at a fixed offered
rate. Capacity conclusions require longer runs, profiling and a rate sweep.

## Controlled configuration

- 1, 10 and 128 upstream addresses; healthy, alternating blocked/healthy and
  all-blocked states. One-target mixed is necessarily healthy.
- Each upstream returns a validated 1,024-byte response after a 2 ms timer.
- HTTP keep-alive; equal weights; random load balancing; 128 connections per
  upstream pool; no configured HTTP retries during performance runs.
  Reactor Netty's automatic reconnect retry is also disabled in both variants.
- Four gateway server and four client event-loop threads; four upstream event
  loops. Each JVM uses a 256 MiB fixed heap and ActiveProcessorCount=8.
- Match caches disabled in both variants, so selector matching stays in the
  measured path. Background upstream health checks disabled; configured targets
  explicitly disable those checks. Application logging is OFF in both variants.
- Actual circuit-breaker state is seeded immediately before each sample.
  The sample duration is below its ten-second recovery window, and success
  counts must match exactly, catching unintended state expiry or routing errors.
- Each fresh load JVM warms its connection with 100 requests before measurement.
  Three samples alternate baseline/optimized order. Client-side concurrency is
  capped at 128. Both successful throughput and total throughput are recorded.
- `p99_ms` measures from client send to complete response body. The separate
  `scheduled_p99_ms` includes delay from the intended arrival time, exposing
  load-generator scheduling and queueing instead of hiding coordinated omission.
- Gateway allocated bytes sum live-thread ThreadMXBean counters. Workers are
  long-lived; counter collection and one control response add a small fixed
  cost per sample. CPU is gateway process CPU; GC counters are process-wide.

The baseline compiles the original DividePlugin from master revision 581bee9f1
into an overriding classpath directory. It also compiles the final
UpstreamCircuitBreaker with only buildKey restored to the original uncached
concatenation. Both variants use identical breaker state-transition/outcome
logic and all other gateway libraries. Therefore the steady-state comparison
covers the Divide path's key/list/admission changes;
it does not compare different HTTP stacks or claim to isolate every individual
instruction. Recovery correctness runs only against the final implementation.
The baseline's old probe path is never used in timed samples because their
blocked windows have not expired.

A preliminary request-local-only implementation increased allocation by about
7.5% for 128 healthy targets; its raw results are retained in
[request-local-only.csv](request-local-only.csv). Retaining every freshly built
key can force temporary strings to escape, while lifecycle guards also have a
cost. The final implementation consequently stores one reusable selector/domain
key on each Upstream, invalidated by URL/selector changes. It introduces no
global memoization map. Both the single-slot key and explicit-target lookup
preserve the breaker's domain-only identity when group/version differ.

Results must still be read per scenario; no uniform latency or CPU improvement
is claimed.

## Final measured results (2026-10-19)

The final matrix contains 54 samples and 108,000 measured HTTP requests, plus
connection warmup and control requests. Successful cases completed every
expected response; all-blocked cases completed zero successful upstream
responses. Observed throughput was 496.60–499.96 requests/s against a target of
500/s. Host: Windows 11, AMD Ryzen 9 8945HX; Microsoft JDK 17.0.18+8-LTS.
See [raw samples](results.csv), [environment](environment.txt) and
[HTTP correctness assertions](correctness.json).

Values are medians across three samples. GC count/time are totals over those
three measurement windows. The raw CSV also includes scheduled-arrival p99 and
gateway CPU per request.

| Targets | State | Bytes/request before → after | Response p99 ms before → after | GC count before → after | GC ms before → after |
| ---: | --- | ---: | ---: | ---: | ---: |
| 1 | healthy | 28,465 → 28,421 | 17.354 → 17.275 | 1 → 3 | 3 → 5 |
| 1 | mixed (healthy) | 27,096 → 26,815 | 16.929 → 17.143 | 0 → 1 | 0 → 1 |
| 1 | blocked | 9,908 → 9,767 | 1.394 → 1.375 | 0 → 0 | 0 → 0 |
| 10 | healthy | 28,390 → 27,358 | 16.885 → 16.897 | 2 → 1 | 6 → 1 |
| 10 | mixed | 28,431 → 27,272 | 16.947 → 16.956 | 1 → 1 | 3 → 1 |
| 10 | blocked | 11,933 → 9,798 | 1.251 → 1.378 | 0 → 1 | 0 → 1 |
| 128 | healthy | 41,720 → 29,226 | 17.020 → 16.922 | 2 → 1 | 6 → 1 |
| 128 | mixed | 41,424 → 28,918 | 16.946 → 17.160 | 2 → 1 | 7 → 2 |
| 128 | blocked | 38,834 → 11,211 | 1.342 → 1.306 | 1 → 1 | 3 → 1 |

At 128 targets, allocation falls by 29.9% (healthy), 30.2% (mixed), and 71.1%
(blocked). The single-target gain is small. Latency does not improve uniformly:
10-target blocked and 128-target mixed p99 are slightly worse. Scheduling-aware
p99 is about 31.5 ms for successful traffic and 16 ms for blocked responses;
these values include upstream timer and client scheduling delay. Windows CPU
accounting and JIT/GC scheduling produce noisy CPU rows, so no aggregate CPU or
capacity improvement is claimed.

## Final profiles

The separate profiling run used one 1,000-request sample per variant/case,
at the same 500 requests/s. Baseline and optimized recordings span 79 and
77 seconds. [Baseline CPU stacks](baseline-execution-samples.txt),
[optimized CPU stacks](optimized-execution-samples.txt), and the
[allocation/execution summary](profile-summary.csv) are exported from JFR.
The public exports contain selected execution/allocation events rather than
the recording's host environment metadata.

There were 135 and 125 execution samples respectively; none contained a direct
key-construction frame at the recorded sampling depth. This profile cannot
quantify key CPU cost. Key-related allocation stacks occurred in 159 baseline
samples (byte arrays/strings) and one optimized sample (a byte array).
These sampling counts include warmup/configuration and are qualitative evidence;
the unprofiled ThreadMXBean measurements above are the per-request comparison.

Summary scope is `key` when a stack includes
`UpstreamCircuitBreaker.buildKey` or `Upstream.buildSelectorKey`, otherwise
`divide` when it includes DividePlugin/CircuitBreakerCandidates, otherwise
`other`. Allocation sample weights are summed within variant/type/scope/class.
To inspect the raw local recording after the profiling command:

```powershell
& "$env:JAVA_HOME/bin/jfr.exe" print --events jdk.ExecutionSample --stack-depth 24 '<run-directory>/baseline.jfr'
& "$env:JAVA_HOME/bin/jfr.exe" print --json --events jdk.ExecutionSample,jdk.ObjectAllocationSample --stack-depth 24 '<run-directory>/optimized.jfr'
```

## Validation

The final targeted reactor run passed 100 tests; the complete load-balancer
suite passed 62 tests, with six overlapping Upstream tests (156 distinct tests
in total). Checkstyle passed, and Apache RAT passed for the load-balancer, base,
HTTP-client and Divide modules. The real HTTP verification passed all 11 checks.

```powershell
./mvnw.cmd -Pdivide-gateway-benchmark -pl shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide -am install '-Dtest=Divide*Test,CircuitBreakerCandidatesTest,UpstreamCircuitBreakerTest,*RetryStrategyTest,NettyHttpClientPluginTest,UpstreamTest' '-Dsurefire.failIfNoSpecifiedTests=false' '-Drat.skip=true' '-Djacoco.skip=true' '-Dmaven.javadoc.skip=true'
./mvnw.cmd -pl shenyu-loadbalancer test '-Djacoco.skip=true' '-Drat.skip=true'
./mvnw.cmd -pl shenyu-loadbalancer,shenyu-plugin/shenyu-plugin-base,shenyu-plugin/shenyu-plugin-httpclient,shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide apache-rat:check
```

## HTTP recovery checks

The verification drives actual transport failures and waits for real production
10-second recovery windows; it does not backdate state or mock the HTTP client.
It checks healthy-sibling availability, one held probe among 65 overlapping
requests, cancellation reopening the wait window, a later successful probe,
explicit-target recovery, removal during an in-flight probe, no route resurrection,
and a single failed probe attempt even with retry=2. In addition, unit tests
cover generation/identity isolation for late callbacks and removed state.

The saved correctness JSON lists each passed assertion. All requests considered
successful must have HTTP status 200 and the exact expected response body.
All-blocked success throughput is zero for both variants; it must not be
compared as successful work against the healthy cases.

## Discovery refresh under HTTP load

The separate `run-discovery.py` experiment reuses the proxy above and the
[Discovery payload fixtures](../../discovery-payload-benchmark.md). It measures
how long a WebSocket refresh takes to become observable through HTTP and
records the latency of concurrent requests. It runs only when invoked.

### Reproduce

Set `JAVA_HOME` to JDK 17 and use Python 3.11 from the repository root. The
Maven goal writes the reactor classpaths for the Java driver. Regenerate
them after changing the checkout or moving the project.

```powershell
./mvnw.cmd -B -ntp -T 5 -Pdivide-gateway-benchmark -pl ':shenyu-plugin-divide,:shenyu-sync-data-websocket,:shenyu-admin' -am test-compile '-Djacoco.skip=true' '-Dmaven.javadoc.skip=true' org.apache.maven.plugins:maven-dependency-plugin:3.6.1:build-classpath '-Dmdep.outputFile=target/discovery-cp.txt'
python docs/benchmarks/divide-gateway/run-discovery.py --smoke
python docs/benchmarks/divide-gateway/run-discovery.py
python docs/benchmarks/divide-gateway/run-discovery.py --reverse
```

Smoke uses ten upstreams and two rounds per representation. A full run
uses 1,000 and 10,000 upstreams with 0 or 768 bytes of seeded metadata
before Base64 encoding. Each case starts a fresh JVM per representation
(1 GiB heap, eight active processors). The first format alternates across
cases. Repeat with `--reverse` to swap that order. Each invocation prints a
new directory under the Divide module's `target` containing one CSV per case
and representation. Discard incomplete runs.

### What the clock covers

- The driver publishes a Discovery `REFRESH` through the Admin listener and
  collector with compact output enabled. A loopback WebSocket server adapts
  the handshake headers and the Jakarta async send interface. The real
  `ShenyuWebsocketClient` advertises `compact-v1` only in the compact case.
  The driver checks the received capability and the presence or absence of
  `discoveryHandlerId` in the first outgoing message.
- The gateway applies the bulk Divide selector first. Half its addresses
  are online. Health checks are disabled and no requests target this pool.
  A second, single-address selector in the same message switches between
  two loopback backends returning A and B. The driver checks both the bulk
  cache count and a revision in the first upstream's props, then verifies
  the marker route. Unexpected HTTP status, body, stale state or timeout
  fails the run.
- After two warmup switches, six rounds pair a no-refresh control with a
  refresh. Four closed-loop HTTP/1.1 workers each wait for a response before
  sending their next request. The window lasts at least one second and
  extends through slower refreshes. `observed_ns` runs from immediately
  before calling the listener to the first observed response from the new
  backend. This includes encoding, socket transfer, decoding, application
  and the time to observe the change via HTTP.
- `requests` and `p99_ns` cover requests started within the window.
  `overlap_requests` and `overlap_p99_ns` select those started between
  publication and observation, including requests completing later.
  Percentiles use nearest rank and are blank below 100 samples. Controls
  have no observation or overlap percentile. Compare corresponding rounds
  and report variation across runs.

All components share a JVM, including the load generator. Scheduling, JIT,
GC and loopback overhead affect the results. This measures a marker route
during a bulk refresh. It excludes database reads, authentication, the full
Admin container, multi-host network costs and balancing traffic across the
bulk pool. Closed-loop load can fall during stalls. Avoid inferring production
capacity or a universal latency improvement from these samples.
