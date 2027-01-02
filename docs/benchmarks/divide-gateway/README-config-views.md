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

# Config-view comparison (issue #8223)

This mode of the Divide HTTP harness compares the gateway before and after
Divide adopts frozen BaseDataCache views. The [CPU-pinned comparison](config-views-pinned.md)
measures forwarding, update-worker allocation and fixed-key retention on the
optimized snapshot. The [selector eligibility retest](config-views-eligibility.md)
compares the optimized snapshot with both the previous PR version and upstream.
The [retired-holder measurements](config-views-refill.md) cover the preceding
version's forwarding rate sweep, update bursts, cache churn and fixed-key retention.
The [earlier comparison](config-views-results.md) and [original samples](config-views-results.csv)
predate the holder change. The upstream and circuit breaker scenarios in `run.ps1`
remain separate.

## Prerequisites and invocation

Use JDK 17 with `JAVA_HOME` set, Git with the baseline commit available, and
PowerShell 7 on Linux or Windows. From a clean checkout at the repository root,
build the benchmark profile and generate the dependency classpath. On Windows
use `./mvnw.cmd` for the two Maven commands.

```bash
./mvnw -B -ntp -Pdivide-gateway-benchmark -pl :shenyu-plugin-divide -am install -DskipTests -Dmaven.javadoc.skip=true -Djacoco.skip=true -Drat.skip=true
./mvnw -B -ntp -Pdivide-gateway-benchmark -pl :shenyu-plugin-divide org.apache.maven.plugins:maven-dependency-plugin:3.1.1:build-classpath -Dmdep.outputFile=target/gateway-classpath.txt
pwsh -NoProfile -File docs/benchmarks/divide-gateway/run-config-views.ps1 -Requests 3000 -Warmup 3000 -Rates 500
```

The runner checks for stale or missing classes, puts local build outputs ahead
of installed jars, and runs without downloading dependencies. Additional modes
from a PowerShell prompt include the following.

```powershell
./docs/benchmarks/divide-gateway/run-config-views.ps1 -CompileOnly
./docs/benchmarks/divide-gateway/run-config-views.ps1
./docs/benchmarks/divide-gateway/run-config-views.ps1 -Rates 500,1000,2000 -Requests 10000
./docs/benchmarks/divide-gateway/run-config-views.ps1 -Sizes 128 -States matched -UpdateCounts 0 -Rates 1000,2000,4000 -Requests 20000 -Warmup 10000
./docs/benchmarks/divide-gateway/run-config-views.ps1 -States matched,no-match,cache-hit,cache-churn -Requests 20000 -Warmup 10000 -RetentionRounds 100
./docs/benchmarks/divide-gateway/run-config-views.ps1 -Profile
```

`-Repeats` is at least three. Baseline/change order alternates on successive
repeats. Every sample gets a fresh gateway JVM; variants never run concurrently.
Both use the same fixture, dependencies, 512 MiB fixed heap, four active CPUs by default,
four server/client loops, 128 client concurrency, 2 ms upstream delay, 1024-byte
body and retries disabled. Every load generator warms the asynchronous client
and gateway together in batches of up to 32 requests (`-Warmup` defaults to
2,000). `-ActiveProcessors` sets the JVM processor count. Profile mode applies the same
JFR profile to both variants; compare unprofiled results separately. Raw JSON,
CSV, logs and optional JFR go only to Divide's `target/config-views-*` directory.
JFR is local diagnostic material, not a sanitized artifact to publish blindly.
The configuration manifest records the production and harness source hashes;
keep it with the raw results so a measurement can be tied to its exact sources.
The December 31 report predates the retired match-cache holder and cannot
validate that implementation.

On Linux, optionally pin the three JVM roles with `taskset` from util-linux.
For example, on a host allowing CPUs 0–3, add `-GatewayCpuSet 0 -ClientCpuSet '1-2' -UpstreamCpuSet 3`.
Use canonical Linux CPU lists (as in `Cpus_allowed_list` in `/proc/self/status`).
Each JVM checks its actual list at startup and fails on a mismatch. The manifest
records the requested lists; omitted roles inherit the runner's affinity. Choose
disjoint sets yourself. Pinning does not reserve CPUs or adjust `-ActiveProcessors`.
Without these options the runner does not require `taskset`.

`-Sizes`, `-States` and `-UpdateCounts` select subsets without changing the default
72-sample matrix per offered rate. They support inexpensive load exploration;
keep all three original states and both sizes in the final comparison.
`cache-churn` is an additional, opt-in state that exercises cache stores on every
request. Choose offered rates using observed throughput, scheduled latency and
gateway/client CPU, then repeat near the workload's saturation knee. A ceiling
shared with the client or upstream is a fixture limit, not measured gateway capacity.

The baseline is the merged upstream parent `befaa1b92d09962125e179063a5478af4196e8ee`.
It includes [generation-keyed matches](https://github.com/apache/shenyu/pull/9491)
and the same plugin name lookup as the candidate. The runner exports exactly
BaseData, ConditionData, PluginData,
RuleData, SelectorData, BaseDataCache, MatchDataCache, SelectorCacheState, SelectorSnapshot, AbstractShenyuPlugin and
DividePlugin using `git show`, then compiles them as classpath overrides.
`DtoSnapshots` and `MatchCacheEligibility` are candidate-only sources. Both are
checked for stale classes and included in the source manifest. The harness is
compiled against the baseline APIs without altering any baseline source. Timed
requests run the actual variant's Divide execute/matching and HTTP forwarding. A small subclass only exposes the rule version/observation
time as response headers and overrides no-selector/no-rule to return explicit
`404 config-no-match`, never a URIPlugin NPE or an accidentally accepted 502.

## Matrix and control API

`gateway <upstreams.json> <ready-file> config-views` enables the new controls.
All servers bind to loopback; there are no credentials or token fixtures.

- `/_bench/config-view?size=1|128&conditions=2&state=matched|no-match|cache-hit|cache-churn`
  publishes 1 or 128 custom-flow selectors, each with 1 or 128 rules. Thus the
  large profile has 128 selectors and 16,384 rules, **not 128 total rules**.
  Every selector/rule has `-Conditions` path-only AND predicates (default 2,
  allowed 1..128); selectors continue to rule matching. One upstream per
  selector is held constant. Exactly one selector/rule matches the last route.
- Matched and selector-no-match run without match caches. Cache-hit repeats the
  same matching URI after warmup with bounded 1024-entry caches and a 10-minute
  TTL. The last untimed matching probe must report positive selector and rule
  hits through the production match observer. The observer is detached before
  timing. Untimed validation also exercises rule misses. The runner checks the
  upstream server's actual request counter against the expected number of
  forwarded load requests (`upstream_successes`) plus one visibility probe for
  burst samples. Thus `upstream_requests` must be zero or one on a 404 workload.
- Optional cache-churn enables the same caches but appends a unique path suffix
  to every measured request. The existing prefix predicates still match the
  same route; every request evaluates and refills the caches instead of taking a
  warm hit. An untimed unique-path probe must report selector and rule evaluation
  before the observer is detached.
- Each state runs both steady (`updates=0`) and burst (`-Burst`, default 32,
  capped at 128) cases. At the load midpoint a separate client task calls
  `/_bench/config-burst?count=N`. The single bounded control worker builds new
  same-ID rule DTOs, publishes through `BaseDataCache.cacheRuleData`, and calls
  `MatchDataCache.removeRuleData("divide")` after each update. No parsed handle
  changes are needed because only the rule name/version changes.
- The first HTTP probe issued after the burst response must see the final
  version via real Divide matching, including the warm cached route. Another
  post-load probe checks it again. This tests **publication visibility**, not
  Admin persistence, transport sync, or atomic multi-object refresh. In-flight
  requests may use older snapshots; a late stale-cache refill fails verification.

`-RetentionRounds N` adds a separate experiment after the latency matrix. Each
size/variant/repeat starts a fresh gateway with caches enabled. Every round
replaces the same rule `-RetentionBurst` times (default 128), then verifies the
new version on a unique matching HTTP path. Explicit GC checkpoints at round
zero, every tenth round and the last round must report an observed collection.
`retention.csv` contains the checkpoints; the corresponding JSON records every
batch and verifies the exact upstream probe count. These updates and collections
are outside timed forwarding samples. This bounds observed retention for the
chosen fixed-size workload, rather than proving a general heap bound.

## Metrics and limitations

The gateway reports allocation bytes, process CPU and GC count/time. Allocation
is a delta across live threads at each endpoint and can miss exiting threads.
The load generator records
complete-body p95/p99 and scheduling-aware p95/p99. The latter includes time
waiting for the intended send slot/concurrency permit. `successes` means exact
expected status/body, not necessarily an upstream response. `sampled_peak_heap`
is the gateway heap high-water mark sampled every 10 ms, not an exact peak or
RSS. `retained_before/after` report heap after explicit GC, outside the timed
window; the runner requires an observed GC. GC and configuration run on one
bounded control worker, never blocking a gateway event loop (GC itself can
still pause the JVM).
`client_cpu_ns` and `client_cpu_cores` cover the load generator's measured window
and help identify a client or shared-host ceiling. They do not include upstream CPU.

Setup is reported separately in each `.setup.json` and CSV: installation elapsed
ns, allocated bytes, CPU, GC and before/after used heap. It includes DTO/handle
construction and cache publication; heap endpoints are not setup peak/retained
heap. The sampled peak covers the load/update window only.

`updateNs` sums only publication + invalidation; `maxUpdateNs` is the maximum
single update and `burstNs` includes DTO construction. `burstWorkerBytes`
(`burst_worker_bytes` in `results.csv`) measures bytes allocated on the control
worker across that same loop, including DTO construction but not the response
or work on other threads. It is not retained heap. `firstVisibleNs` is
measured on the **gateway clock**, from final publication completion to the
first post-ack probe's Divide observation; it includes control round-trip and
probe scheduling. It is an upper bound from one verified probe, not the earliest
visibility among all concurrent requests. Intermediate burst versions are not
individually probed. Burst allocation/CPU include control/probe work and cannot
be attributed solely to application requests. Gateway metrics are captured
after draining load and the update task; latency elapsed time covers the load.

Fixed-rate throughput is only observed throughput at that offered rate, **not
capacity**. Use `-Rates` to sweep toward saturation and inspect errors plus
scheduled latency/queueing; increase requests/duration and check client CPU as
well. Warmup length and the 128-request concurrency limit affect the observed
rates and tails. All child processes and HTTP controls have deadlines and owned
process cleanup. Increase `-TimeoutSeconds` for longer sweeps, not to hide hangs.
