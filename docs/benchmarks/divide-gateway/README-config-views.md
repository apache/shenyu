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
Divide adopts frozen BaseDataCache views. See the [measured comparison](config-views-results.md)
and [individual samples](config-views-results.csv). The upstream and circuit
breaker scenarios in `run.ps1` remain separate.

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

The baseline is the merged upstream parent `befaa1b92d09962125e179063a5478af4196e8ee`.
It includes [generation-keyed matches](https://github.com/apache/shenyu/pull/9491)
and the same plugin name lookup as the candidate. The runner exports exactly
BaseData, ConditionData, PluginData,
RuleData, SelectorData, BaseDataCache, MatchDataCache, AbstractShenyuPlugin and
DividePlugin using `git show`, then compiles them as classpath overrides.
It does not export DtoSnapshots or alter any baseline source. The harness is
compiled against those baseline APIs and does not reference `readOnly()` or
DtoSnapshots. Timed requests run the actual variant's Divide execute/matching
and HTTP forwarding. A small subclass only exposes the rule version/observation
time as response headers and overrides no-selector/no-rule to return explicit
`404 config-no-match`, never a URIPlugin NPE or an accidentally accepted 502.

## Matrix and control API

`gateway <upstreams.json> <ready-file> config-views` enables the new controls.
All servers bind to loopback; there are no credentials or token fixtures.

- `/_bench/config-view?size=1|128&conditions=2&state=matched|no-match|cache-hit`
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

Setup is reported separately in each `.setup.json` and CSV: installation elapsed
ns, allocated bytes, CPU, GC and before/after used heap. It includes DTO/handle
construction and cache publication; heap endpoints are not setup peak/retained
heap. The sampled peak covers the load/update window only.

`updateNs` sums only publication + invalidation; `maxUpdateNs` is the maximum
single update and `burstNs` includes DTO construction. `firstVisibleNs` is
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
