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

# HTTP gateway experiments

Two independent experiments run against real Admin and full gateway processes.
Both use HTTP long polling, PostgreSQL and the Divide plugin. Use a dedicated
Docker engine. The scripts publish random IPv4 loopback ports, generate a
unique Compose project per case and remove only that project's containers,
network and volumes on exit. They do not reuse a running Admin or database.
Only synthetic requests belong in these fixtures.

## Prepare a matched pair of images

Use a clean checkout, Python 3.10+, a JDK 17 with `javac` and `jar`, Docker
with BuildKit and Compose v2. Allow at least 6 GiB for Docker. Use the same
architecture and pinned JVM base for both images. Run the following commands from the repository root.

```sh
set -eu
revision=$(git rev-parse HEAD)
./mvnw -B -ntp -Prelease -pl shenyu-dist/shenyu-admin-dist,shenyu-dist/shenyu-bootstrap-dist -am package -DskipTests
work=$(mktemp -d)
docker pull eclipse-temurin:17-jre-jammy
java_image=$(docker image inspect eclipse-temurin:17-jre-jammy --format '{{index .RepoDigests 0}}')
docker pull postgres:16-bookworm
docker pull python:3.12-alpine
export ADMIN_IMAGE=shenyu-bench-admin:$revision
export GATEWAY_IMAGE=shenyu-bench-gateway:$revision
for component in admin bootstrap; do
  case "$component" in
    admin) main=org.apache.shenyu.admin.ShenyuAdminBootstrap; tag=$ADMIN_IMAGE ;;
    bootstrap) main=org.apache.shenyu.bootstrap.ShenyuBootstrapApplication; tag=$GATEWAY_IMAGE ;;
  esac
  mkdir "$work/$component"
  tar -xzf shenyu-dist/shenyu-"$component"-dist/target/apache-shenyu-*-"$component"-bin.tar.gz \
    --strip-components=1 -C "$work/$component"
  docker build -f script/performance/minimal-http/Dockerfile \
    --build-context "distribution=$work/$component" \
    --build-arg "JAVA_IMAGE=$java_image" --build-arg "MAIN_CLASS=$main" \
    --label "org.opencontainers.image.revision=$revision" -t "$tag" script/performance/minimal-http
done
export PG_JDBC="$HOME/.m2/repository/org/postgresql/postgresql/42.7.13/postgresql-42.7.13.jar"
```

Point `PG_JDBC` at a local PostgreSQL JDBC jar if your cache differs. The
packaging step skips tests. Run the driver checks separately. Give each
experiment a new output directory outside the checkout.

```sh
bench=script/performance/http-gateway
python3 -B -m unittest discover -s "$bench"
python3 -B "$bench/benchmark.py" shadow --output "$work/shadow"
python3 -B "$bench/benchmark.py" sync --output "$work/sync"
python3 -B "$bench/benchmark.py" sync --pattern sustained --output "$work/sync-sustained"
python3 -B "$bench/benchmark.py" sync --groups multi --output "$work/sync-multi"
python3 -B "$bench/benchmark.py" sync --pattern sustained --groups multi --output "$work/sync-sustained-multi"
```

The defaults use three rounds, reverse order on alternate rounds, 100
scheduled business requests per second and nine seconds of gateway warmup.
Use `--rounds`, `--rps` and `--warmup` consistently. Keep the engine idle,
avoid simultaneous builds and record the machine and Docker limits. Admin
and each gateway have two CPUs, 1500 MiB and a 384–768 MiB Java heap. The
driver refuses missing or different image revision labels. The checkout
supplies the database schema. Pass `--schema` when testing a different
revision.

## Shadow traffic (#7933)

A successful primary response must have status 200, the primary route
header and the expected echo including its request ID. Each case starts
with a direct control to the same echo backend. Gateway and control each
run for `--seconds` (default 12). Every eligible request is sampled when
enabled, with 32 in flight, 64 queued and a 200 ms shadow timeout.

| Target | Expected comparison | Expected candidate receipts |
| --- | --- | --- |
| Disabled rule | None | None |
| Healthy | MATCH | One per ID |
| 80 ms delay | MATCH | One per ID |
| HTTP 503 | MISMATCH | One per ID |
| 400 ms delay | SHADOW_FAILED | One per ID |
| Closed port | SHADOW_FAILED | None |

To isolate a failure, repeat one case with `--mode slow --seconds 12`.
The candidate records IDs and the shadow marker. The gateway reporter logs
outcomes separately. The driver drains warmup before taking a baseline and
checks both sources after load. Missing, duplicated or misdirected copies
invalidate the case. The closed-port case still requires one failure report
per primary. Reporting at DEBUG is intentional and adds work to the enabled
cases. The disabled baseline keeps the starter installed. This small GET
workload does not establish throughput limits, streaming support or the
cost of large response comparisons.

## HTTP cache rebuilds (#7839)

The two cases change only `shenyu.sync.http.cache-rebuild-window`, from
0 ms to 10 ms. Two gateways subscribe to separate namespaces. Admin uses
the same logical routes in each fresh database. After registration, the
driver refreshes both namespaces via `/namespace-plugin/syncPluginAll`
before starting either gateway so the initial snapshots include the
registered upstreams. This setup runs outside the measured interval. The
driver warms both gateways and three rounds of writes. It replays a
fixed 24-second trace without adapting to response speed, selectable with
`--pattern {burst,sustained}` (default `burst`) and
`--groups {rule,multi}` (default `rule`).

- Business traffic uses one stable route in the first namespace.
- `--pattern burst` submits eight bursts, two seconds apart, each with
  eight independent updates spaced 0.25 ms apart. `--pattern sustained`
  submits the same 64 independent updates steadily every 250 ms from
  second 1.25 through second 17.00, acting as a continuous sparse control
  wider than the 10 ms window. In both patterns, the first 32 updates
  stay in the first namespace and the remaining 32 span both namespaces.
- `--groups rule` mutates eight Divide rules under `/bench` per
  namespace and deletes the entire second rule group in one batch at
  second 19. `--groups multi` interleaves 32 Divide rule updates and
  32 Divide selector updates (`PUT /selector/{id}` across four dedicated
  `/sel0`–`/sel3` selectors per namespace, each with a fixed child rule),
  then deletes all selectors in the second namespace at second 19
  (cascading all child rules so both groups become empty in that
  namespace).
- Each update gets a new path. The driver checks that it misses before the
  write and reaches the backend afterward. It also checks retirement of
  the old path. After the second-19 batch delete, all eight second-namespace
  paths must disappear while all eight first-namespace paths keep routing.
  In the multi-group delete, only a missing selector (`-107`) confirms
  removal. A missing rule (`-102`) or unavailable upstream (`-119`) is
  recorded as `pending` while the delete propagates. Either response before
  the delete or after confirmed removal invalidates the run. Visibility
  rows retain the probed path's group even for the shared batch delete.
- The first successful post-write probe measures observed visibility,
  including HTTP and scheduling time. Probes start at 5 ms, repeat at
  20 ms intervals and continue more sparsely through 1.5 s. The driver
  rejects a missing transition or a later regression. The acknowledgement
  delta can be negative if a gateway applies a change before Admin responds.
  The window alone cannot bound the observed propagation delay.
- PostgreSQL statement deltas are scoped to the Admin role and database.
  Data SQL includes SELECT, WITH, INSERT, UPDATE and DELETE. Transaction
  commands and the observer's own queries are excluded. The namespace
  `rule` (and, in `--groups multi`, `selector`) SELECT counts are proxies
  for rebuild work; `result.json` reports both totals and per-group
  breakdown. Inspect `sql.csv` if mapper SQL changes. For `--groups rule`,
  the driver verifies 64 rule updates, one batch rule deletion and 65 audit
  entries. For `--groups multi`, it verifies 32 rule updates, 32 selector
  updates, one batch selector deletion, one cascaded rule deletion and
  66 audit entries. Every round must share the same trace hash.

## Read the evidence

`inputs.json` records image IDs and file hashes. `results.json` is written only
after all cases pass. Keep individual results and failures. For each case
inspect the raw request CSV, client scheduling lag, nearest-rank latency
percentiles, JVM samples and shadow receipts or SQL and visibility rows.
A 100 ms JDK sampler reports process CPU in cores, allocated heap bytes,
collection time and peak sampled heap use. Heap use excludes native memory.
The driver opens a new local connection per call and uses up to 64 workers.
On hosts with a smaller ephemeral port range or longer `TIME_WAIT` (such as
Windows), pass `--cooldown` (for example `--cooldown 85`) to pause between
cases so loopback sockets drain. If the direct control or client cannot sustain
the requested rate, reduce load or isolate the driver before interpreting latency. Compare individual
rounds and report variation. Do not infer peak capacity from a fixed-rate run.
