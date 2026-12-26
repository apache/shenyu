<!--
  Licensed to the Apache Software Foundation (ASF) under one or more
  contributor license agreements.  See the NOTICE file distributed with
  this work for additional information regarding copyright ownership.
  The ASF licenses this file to You under the Apache License, Version 2.0
  (the "License"); you may not use this file except in compliance with
  the License.  You may obtain a copy of the License at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
-->

# Gateway Autoscaling Metrics

Apache ShenYu exposes bounded Prometheus metrics for gateway request concurrency, long-lived stream sessions, draining state, shared executor saturation, and upstream HTTP client connection pools when the `metrics` plugin is enabled.

## Exported Metrics

| Metric | Type | Labels | Description |
| --- | --- | --- | --- |
| `shenyu_gateway_requests_inflight` | Gauge | *(none)* | Active gateway requests currently executing in `ShenyuWebHandler`. |
| `shenyu_gateway_streams_active` | Gauge | `protocol` (`sse`, `websocket`) | Active long-lived SSE responses and proxied WebSocket sessions. |
| `shenyu_gateway_draining` | Gauge | *(none)* | Instance shutdown drain state (`0` = serving, `1` = draining). |
| `shenyu_gateway_threadpool_active_threads` | Gauge | `pool` (`shared`) | Active worker threads in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_max_threads` | Gauge | `pool` (`shared`) | Configured maximum worker threads in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_queue_size` | Gauge | `pool` (`shared`) | Queued task backlog in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_rejected_total` | Counter | `pool` (`shared`) | Cumulative executions rejected after queue retry. |
| `shenyu_httpclient_pool_pending_acquires` | Gauge | `pool` | Current queued acquisitions aggregated across all destinations in the pool (for HTTP/2, sums Reactor Netty's pending stream gauge, whose stream queue is not bounded by `pendingAcquireMaxCount`). |
| `shenyu_httpclient_pool_max_connections` | Gauge | `pool` | Configured per-destination maximum connections for the HTTP client pool (summed if multiple active providers share the pool name). |
| `shenyu_httpclient_pool_max_pending_acquires` | Gauge | `pool` | Configured per-destination maximum pending acquires for the HTTP client pool (`-1` when unbounded). |
| `shenyu_httpclient_pool_acquire_total` | Counter | `pool`, `outcome` (`success`, `timeout`, `rejected`, `cancelled`, `error`) | Cumulative connection or HTTP/2 stream acquisition outcomes by pool and terminal state. |

> **Population & scope notes:** An active SSE or proxied WebSocket exchange can be counted in both `shenyu_gateway_requests_inflight` and `shenyu_gateway_streams_active`; do not treat them as disjoint or sum them. For HTTP client pools, `maxConnections` and `pendingAcquireMaxCount` apply per destination in Reactor Netty, whereas `shenyu_httpclient_pool_pending_acquires` aggregates queued borrowers across all destinations in the named pool.

## Enabling Collection

| Configuration / Activation | Default | Effect |
| --- | --- | --- |
| `shenyu.metrics.enabled` (with Prometheus `metrics` plugin active) | `false` | Enables `PrometheusMetricsService`, registers `GatewayAutoscalingMetricsCollector`, and activates request/stream tracking hooks in `ShenyuWebHandler` and `WebSocketPlugin`. When disabled, tracking hooks are skipped on the hot path. |
| `shenyu.httpclient.pool.metrics` | `false` | When `false`, registers Reactor Netty `ConnectionProvider.MeterRegistrar` directly with `HttpClientPoolAutoscalingMetrics` without Micrometer. When `true`, preserves existing `shenyu.httpclient.pool.acquire` Micrometer timers and bridges Reactor Netty's `pending.connections`/`pending.streams` gauges into `shenyu_httpclient_pool_pending_acquires`. |

## Graceful Shutdown and Drain Ordering

Spring `SmartLifecycle` phases order gateway shutdown cleanly from highest phase to lowest phase:

| Phase | Component | Behavior |
| --- | --- | --- |
| `Integer.MAX_VALUE` | `GatewayDrainLifecycle` | Marks `shenyu_gateway_draining = 1` before web-server draining begins. |
| `Integer.MAX_VALUE - 1024` | Spring Boot `WebServerGracefulShutdownLifecycle` | Stops accepting new connections and drains active reactive requests. |
| `Integer.MAX_VALUE - 4096` | `ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor` | Keeps `shared` pool alive across ordinary `stop()`/`start()` restarts; shuts down only on `ContextClosedEvent`/`destroy()` after web draining completes or times out. |

Recommended optional settings in `shenyu-bootstrap/src/main/resources/application.yml` for Kubernetes rollouts and safe scale-down:

| Setting | Suggested Value | Purpose |
| --- | --- | --- |
| `server.shutdown` | `graceful` | Enables Netty graceful request draining before shutdown finishes. |
| `spring.lifecycle.timeout-per-shutdown-phase` | `30s` (must exceed worst-case drain duration) | Bounds each `SmartLifecycle` shutdown phase inside Pod `terminationGracePeriodSeconds`. |
| `management.endpoint.health.probes.enabled` | `true` | Exposes explicit `/actuator/health/liveness` and `/actuator/health/readiness` endpoints when not auto-detected by `KUBERNETES_SERVICE_HOST`. |

## Admin Tightened Pod Regex Matching and Long Deployment Names

When `shenyu-admin` evaluates `shenyu.k8s.prometheus.queries.*` rules in `ADMIN` mode:

- Prometheus rule templates support explicit positional formatting arguments: `%1$s` (`shenyu.k8s.deployment.namespace`), `%2$s` (raw `shenyu.k8s.deployment.name`), and `%3$s` (the ShenYu-resolved Deployment Pod regex matcher).
  - Built-in default queries in `application.yml` use `namespace='%1$s', pod=~'%3$s'`. When `deployment.name` is `46` characters or fewer, `%3$s` expands to `<escapedDeploymentName>-[a-z0-9]{1,10}-[a-z0-9]{5}` (isolating prefix-overlapping Deployments such as `gateway` vs `gateway-canary` and StatefulSets such as `gateway-foo-0`; sibling workloads named `<deployment>-<up to 10 alnum>-<5 alnum>` still match).
  - Templates referencing `%3$s` must use explicit positional specifiers (`%1$s`, `%2$s`, `%3$s`) across the whole template (allowing repeated selectors such as ratios) and fail closed with a rate-limited `WARN` if mixed with unindexed `%s` or relative `%<s`. Custom templates without `%3$s` preserve standard 2-argument formatting (`String.format(template, namespace, deploymentName)`). Operators maintaining custom `application.yml` copies should update `pod=~'%s.*'` rules to `namespace='%1$s', pod=~'%3$s'`.
- Because Kubernetes truncates ReplicaSet Pod-name prefixes beyond 58 characters, Deployment names longer than **46 characters** resolve non-terminal Deployment-owned Pod names (`pod-template-hash` + `controller=true` ReplicaSet `ownerReference`) once per tick (`shenyu.k8s.scale.monitor-interval`, default `10s`) via a paginated namespace-wide `listNamespacedPod` (`limit=500`) call (`%3$s` -> `pod1|pod2|...`), switching Prometheus requests from `GET` to `POST /api/v1/query` (`application/x-www-form-urlencoded`) when the encoded GET request URL exceeds `2048` characters; tune `monitor-interval` accordingly on large namespaces. To keep rule query scope a consistent superset (preventing undercounting during rolling updates), query Pod discovery excludes `Succeeded` / `Failed` terminal Pods while retaining non-terminal terminating Pods, matching the static short-name regex branch. If Kubernetes explicitly reports zero non-terminal owned Pods, rule collection returns `null`; if Kubernetes lookup fails or lacks `pods/list` RBAC, Admin logs a rate-limited `WARN` and falls back to prefix matching (`<escapedPrefixUpTo58Chars>.*`).

Required Admin RBAC:

- Always required: `get` on `apps/deployments`, and `get` / `update` on `apps/deployments/scale`.
- Conditionally required (when `deployment.name` exceeds 46 characters or `block-scale-down-with-active-streams` is `true`): `list` on core `pods`.

```yaml
apiVersion: rbac.authorization.k8s.io/v1
kind: Role
metadata:
  name: shenyu-admin-autoscaler
  namespace: shenyu
rules:
  # Always required
  - apiGroups: ["apps"]
    resources: ["deployments"]
    verbs: ["get"]
  - apiGroups: ["apps"]
    resources: ["deployments/scale"]
    verbs: ["get", "update"]
  # Conditionally required when deployment.name > 46 chars or block-scale-down-with-active-streams=true
  - apiGroups: [""]
    resources: ["pods"]
    verbs: ["list"]
```

## Active-Stream Scale-Down Guard

Operators terminating long-lived SSE or WebSocket gateway sessions prematurely on scale-down can opt in to `shenyu.k8s.scale.block-scale-down-with-active-streams: true` (default `false`):

| Property | Default | Effect |
| --- | --- | --- |
| `shenyu.k8s.scale.block-scale-down-with-active-streams` | `false` | When `true`, dynamic scale-down verifies Pod and active-stream telemetry before scaling replicas down (after Deployment readiness and `minReplicas` checks pass). |
| `shenyu.k8s.scale.max-active-streams-for-scale-down` | `0` | Maximum total active streams across all expected owned Pods before scale-down is vetoed (clamped to `>= 0`). With the default `0`, dynamic scale-down stays paused as long as any long-lived stream remains active. |

Fail-closed verification rules before dynamic scale-down proceeds:

- **Prometheus label contract**: `GatewayAutoscalingMetricsCollector` exports `shenyu_gateway_streams_active` with only the `protocol` (`sse`, `websocket`) label. Prometheus Kubernetes service-discovery / scrape relabeling **must** attach `namespace` and `pod` labels; if either label is absent, completeness verification fails closed and blocks dynamic scale-down indefinitely.
- **Kubernetes Pod completeness**: Before scaling down, Admin freshly enumerates non-terminal Deployment-owned Pods (`pods/list` RBAC required regardless of Deployment name length). `DeploymentPodDiscovery` returns raw `deletionTimestamp` metadata without applying scale-down policy; `ActiveStreamsScaleDownGuard` blocks while any owned non-terminal Pod is still terminating within `deletionTimestamp + 60s` (`now <= deletionTimestamp + 60s`), ignores overdue terminating Pods past `60s` with a rate-limited `WARN` so stuck deletions do not wedge scale-down forever, and requires the active non-terminating owned Pod count to equal Deployment `spec.replicas`.
- **Per-Pod PromQL protocol completeness & freshness**: Admin queries `shenyu_gateway_streams_active{namespace='<namespace>', pod=~'<pod1|pod2|...>', protocol=~'sse|websocket'}` using the sorted, RE2-escaped `expectedPods` alternation (switching from `GET` to `POST /api/v1/query` when the percent-encoded GET URL exceeds `2048` characters, and appending `(time() - timestamp(...)) <= <max-metric-staleness-ms / 1000>` in **seconds** whenever `max-metric-staleness-ms > 0`). It deduplicates duplicate `(pod, protocol)` targets via `max`, and requires timestamped, finite, non-negative `sse` and `websocket` samples for every expected Pod with no warnings and within `MetricSampleGuards` staleness and `60s` future-skew limits. When this guard is enabled, set `max-metric-staleness-ms` significantly higher than your Prometheus `scrape_interval` (recommended `>= 2x`, because Prometheus defaults to `1m`, which otherwise sits on the boundary of the default `60000ms` staleness limit). Setting `max-metric-staleness-ms: 0` is **not recommended** when enabling this guard because it disables inline PromQL `timestamp(...)` source-age filtering (logs a rate-limited `WARN`).
- **Cooldown preservation & polling frequency**: When the guard blocks a dynamic scale-down, Kubernetes scaling is skipped without advancing the scale-down stabilization window. While rules keep voting `SCALE_DOWN` and active streams remain above threshold, the guard re-evaluates once per `monitor-interval` (default `10s`: one Pod list plus one Prometheus query). Fixed-replica and time-window actions (`scaleByNum`) bypass the active-stream guard.

## Rule Metric Source Freshness Guard

Prometheus instant queries (`/api/v1/query`) stamp response `value[0]` with the evaluation timestamp rather than the underlying scrape timestamp, so response-timestamp checks alone cannot detect lingering stale samples inside Prometheus's lookback window (default `5m`). Admin supports companion source-age probes evaluated on dynamic `SCALE_DOWN` only:

| Property | Default | Effect |
| --- | --- | --- |
| `shenyu.k8s.scale.source-freshness-mode` | `off` | Opt-in policy for rule-metric probes on dynamic `SCALE_DOWN`: `off` skips all rule-metric source-age probes (preserving pre-PR upgrade behavior); `best-effort` checks configured probes and warns/allows unconfigured rules; `strict` vetoes when any enabled rule (including `NEUTRAL` rules with blank `minimum`) lacks a configured probe. |
| `shenyu.k8s.prometheus.request-timeout-ms` | `5000` | Overall ceiling in milliseconds for Prometheus instant queries; each per-phase timeout is capped at this value (falls back to `5000` when `<= 0`, capped at `120000`). |
| `shenyu.k8s.prometheus.connect-timeout-ms` | `5000` | OkHttp connect timeout in milliseconds for Prometheus instant queries (falls back to `5000` when `<= 0`, capped at the request ceiling). |
| `shenyu.k8s.prometheus.read-timeout-ms` | `5000` | OkHttp read timeout in milliseconds for Prometheus instant queries (falls back to `5000` when `<= 0`, capped at the request ceiling). |
| `shenyu.k8s.prometheus.call-timeout-ms` | `5000` | OkHttp whole-call timeout in milliseconds for Prometheus instant queries (falls back to `5000` when `<= 0`, capped at the request ceiling). |
| `shenyu.k8s.prometheus.freshness-queries.<metric>` | Built-in probes for `cpu_usage`, `memory_usage`, `request_count` | Companion PromQL returning the oldest source sample age in seconds, reusing `%1$s`/`%2$s`/`%3$s` formatting, Pod discovery, and GET/POST handling. |

Key operational contracts and boundaries:

- **Bare instant-vector selector**: Always pass a bare vector selector (for example `http_requests_total{namespace='%1$s', pod=~'%3$s'}`) to `timestamp(...)`. Wrapping computed expressions such as `rate(...)` returns Prometheus evaluation time instead of the underlying sample time.
- **Scale-down only, fail-closed, all enabled rules probed**: Probes run only after a monitoring tick selects `SCALE_DOWN` and passes cooldown/opposing-rule checks, never on `SCALE_UP`, and outside `ScaleObserver`'s state lock (cooldown is re-checked after probing). All enabled rules in the round—including `NEUTRAL` rules with a blank `minimum`—are checked so a stale scale-up-only rule cannot silently authorize scale-down; under `strict`, every enabled rule must have a `freshness-queries` entry. Setting `max-metric-staleness-ms <= 0` skips all rule-metric probes. Empty results, query errors, Prometheus `warnings`, response future-skew/staleness, negative/non-finite values, or ages strictly greater than `max-metric-staleness-ms / 1000` veto `SCALE_DOWN` without arming `scale-down-stabilization-ms`. While rules keep voting `SCALE_DOWN` and a probe vetoes, each probed rule re-queries once per `monitor-interval` (default `10s`) reusing the tick's `RoundScope`.
- **Stale samples vs missing series**: Source-age probes guard against lingering old samples still returned by Prometheus (such as explicit-timestamp cAdvisor metrics), **not** against disappearing series caused by lost scrape targets (`StaleNaN`). Per-Pod series completeness is enforced separately by the opt-in active-stream guard.
- **Independent from active-stream guard**: `source-freshness-mode: off` governs rule-metric probes only and does not disable inline `timestamp(...)` filtering inside `ActiveStreamsTelemetryClient` (which continues to follow `max-metric-staleness-ms > 0`).
- **cAdvisor timestamps, container restarts, and `scrape_interval`**: cAdvisor attaches collection timestamps to `container_cpu_usage_seconds_total` and `container_memory_usage_bytes` (`honor_timestamps: true`, `track_timestamps_staleness: false` by default in Prometheus). Built-in `cpu_usage` and `memory_usage` probes use `time() - min(max by (pod) (timestamp(...)))` so a container restart inside a still-running Pod (leaving a previous cAdvisor `id` series in the `5m` lookback) does not cause false vetoes. Before enabling `best-effort` or `strict`, set `max-metric-staleness-ms` to at least `2x` your `scrape_interval` (Prometheus's `1m` default otherwise sits on the `60000ms` boundary). Without `track_timestamps_staleness: true` (Prometheus `>= 2.48.0`) or `honor_timestamps: false` on the cAdvisor scrape job, deleted Pods after rollouts can keep dynamic `SCALE_DOWN` paused for up to Prometheus's `5m` lookback window (operators can remove the `cpu_usage` / `memory_usage` entries under `freshness-queries` to opt out under `best-effort`).
- **Keep custom queries aligned**: When overriding `shenyu.k8s.prometheus.queries.<metric>`, update or remove the corresponding `shenyu.k8s.prometheus.freshness-queries.<metric>` entry so the probe queries the same underlying series.
