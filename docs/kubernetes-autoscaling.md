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

# Gateway Autoscaling and Graceful Draining Guide

Apache ShenYu exposes bounded Prometheus metrics for request concurrency, long-lived stream sessions, draining state, shared executor saturation, and upstream HTTP client connection pools. It also enforces mutually exclusive replica ownership between `shenyu-admin` and external Kubernetes autoscalers (HPA v2 or KEDA).

## 1. Mutually Exclusive Replica Ownership

Only **one** controller may write `Deployment/scale` replicas for a gateway Deployment at any time.

| Ownership Mode | `shenyu.k8s.scale.controller` | `shenyu.k8s.scale.enabled` | Replica Writer | Recommended For |
| --- | --- | --- | --- | --- |
| Disabled | `DISABLED` (or omitted) | `false` | None (static Deployment) | Non-Kubernetes or static clusters |
| External | `EXTERNAL` | `false` or `true` (ignored by Admin) | HPA v2 **or** KEDA | Production Kubernetes clusters |
| Admin-Managed | `ADMIN` | `false` or `true` (explicit `ADMIN` wins) | `shenyu-admin` (`KubernetesScaler`) | Legacy Admin-driven policy setups |
| Admin-Managed (legacy) | *(omitted)* | `true` | `shenyu-admin` (`KubernetesScaler`) | Backward compatibility |

> **Warning:** Never run `shenyu-admin` in `ADMIN` mode alongside an HPA or KEDA `ScaledObject`. Never deploy both a standalone HPA and a KEDA `ScaledObject` targeting the same Deployment.

- Omitting `controller` preserves legacy behavior: `enabled=false` maps to `DISABLED`; `enabled=true` maps to `ADMIN`.
- Any unrecognized `controller` value logs a warning and degrades to `DISABLED`.

## 2. Gateway Metrics and Graceful Shutdown

### Exported Metrics

| Metric | Type | Labels | Description |
| --- | --- | --- | --- |
| `shenyu_gateway_requests_inflight` | Gauge | *(none)* | Active gateway requests currently executing in `ShenyuWebHandler`. |
| `shenyu_gateway_streams_active` | Gauge | `protocol` (`sse`, `websocket`) | Active SSE responses and proxied WebSocket sessions. |
| `shenyu_gateway_draining` | Gauge | *(none)* | Instance drain state (`0` = serving, `1` = draining). |
| `shenyu_gateway_threadpool_active_threads` | Gauge | `pool` (`shared`) | Active worker threads in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_max_threads` | Gauge | `pool` (`shared`) | Configured maximum worker threads in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_queue_size` | Gauge | `pool` (`shared`) | Queued task backlog in registered data-plane thread pools. |
| `shenyu_gateway_threadpool_rejected_total` | Counter | `pool` (`shared`) | Cumulative executions rejected after queue retry. |
| `shenyu_httpclient_pool_pending_acquires` | Gauge | `pool` | Queued acquisitions summed across all destinations in the pool. For HTTP/2, sums Reactor Netty's pending stream gauge, which is not bounded by `pendingAcquireMaxCount`. |
| `shenyu_httpclient_pool_max_connections` | Gauge | `pool` | Configured per-destination max connections. Summed if multiple active providers share the pool name. |
| `shenyu_httpclient_pool_max_pending_acquires` | Gauge | `pool` | Configured per-destination max pending acquires (`-1` when unbounded). |
| `shenyu_httpclient_pool_acquire_total` | Counter | `pool`, `outcome` (`success`, `timeout`, `rejected`, `cancelled`, `error`) | Cumulative connection or HTTP/2 stream acquisition outcomes by pool and terminal state. |

> **Scope notes:**
> - Active SSE or proxied WebSocket requests are counted in **both** `shenyu_gateway_requests_inflight` and `shenyu_gateway_streams_active`. Do not sum them.
> - Reactor Netty applies `maxConnections` and `pendingAcquireMaxCount` per destination, while `shenyu_httpclient_pool_pending_acquires` aggregates across all destinations in the named pool.

### Enabling Collection

Metrics collection is configured on the **gateway**, not via an Admin database plugin toggle.

| Property | Default | Behavior |
| --- | --- | --- |
| `shenyu.metrics.enabled` | `false` | Requires `shenyu-spring-boot-starter-plugin-metrics` on the gateway classpath. Enables `PrometheusMetricsService`, registers `GatewayAutoscalingMetricsCollector`, and activates tracking hooks in `ShenyuWebHandler` and `WebSocketPlugin`. Skipped on the hot path when `false`. |
| `shenyu.httpclient.pool.metrics` | `false` | When `false`, registers Reactor Netty `ConnectionProvider.MeterRegistrar` directly with `HttpClientPoolAutoscalingMetrics` without Micrometer. When `true`, keeps existing `shenyu.httpclient.pool.acquire` Micrometer timers and bridges `pending.connections`/`pending.streams` gauges into `shenyu_httpclient_pool_pending_acquires`. |

### Prometheus Scraping and Label Relabeling

Gateway `/metrics` exports `shenyu_gateway_streams_active` (with only `protocol`) and other autoscaling series without `namespace` or `pod` labels. Attach both labels during Prometheus Kubernetes service discovery; otherwise Admin's active-stream guard, Prometheus Adapter rules, and KEDA queries cannot match per-Pod series.

```yaml
scrape_configs:
  - job_name: shenyu-gateway
    scrape_interval: 15s
    scrape_timeout: 10s
    kubernetes_sd_configs:
      - role: pod
        namespaces:
          names: [shenyu]
    relabel_configs:
      - source_labels: [__meta_kubernetes_pod_container_port_name]
        regex: metrics
        action: keep
      - source_labels: [__meta_kubernetes_pod_phase]
        regex: (Pending|Succeeded|Failed)
        action: drop
      - source_labels: [__meta_kubernetes_namespace]
        target_label: namespace
      - source_labels: [__meta_kubernetes_pod_name]
        target_label: pod
      - source_labels: [__meta_kubernetes_pod_label_app]
        target_label: app
```

### Graceful Shutdown and Drain Ordering

Spring `SmartLifecycle` stops components from highest phase to lowest:

| Phase | Component | Behavior |
| --- | --- | --- |
| `Integer.MAX_VALUE` | `GatewayDrainLifecycle` | Marks `shenyu_gateway_draining = 1` before web-server draining starts; when `shenyu.drain.enabled=true`, also closes the admission gate and starts the one-way bounded shutdown drain deadline (`shenyu.drain.deadline-millis`, default `25000`) without blocking the shutdown phase. |
| `Integer.MAX_VALUE - 1024` | Spring Boot `WebServerGracefulShutdownLifecycle` | Stops accepting new connections and drains active reactive requests. |
| `Integer.MAX_VALUE - 4096` | `ShenyuThreadPoolExecutorDestructor` | Keeps the `shared` pool alive across `stop()`/`start()` restarts; shuts down only on `ContextClosedEvent`/`destroy()` after web draining completes or times out. |

Recommended settings in `shenyu-bootstrap/src/main/resources/application.yml` for Kubernetes rollouts and scale-down:

| Setting | Suggested Value | Purpose |
| --- | --- | --- |
| `server.shutdown` | `graceful` | Drains active Netty requests before shutdown completes. |
| `spring.lifecycle.timeout-per-shutdown-phase` | `30s` | Bounds each `SmartLifecycle` shutdown phase inside Pod `terminationGracePeriodSeconds`. Size above worst-case drain time. |
| `shenyu.drain.enabled` | `true` (opt-in; default `false`) | Closes the request admission gate and enforces a bounded deadline on in-flight requests during shutdown. |
| `shenyu.drain.deadline-millis` | `25000` | Maximum time in milliseconds to wait for in-flight requests after shutdown drain starts; keep strictly smaller than `spring.lifecycle.timeout-per-shutdown-phase`. |
| `management.endpoint.health.probes.enabled` | `true` | Exposes `/actuator/health/liveness` and `/actuator/health/readiness` when not auto-detected via `KUBERNETES_SERVICE_HOST`. |

> **Note:** Keep `shenyu.drain.deadline-millis` strictly smaller than `spring.lifecycle.timeout-per-shutdown-phase` (startup logs a `WARN` if it is not). When an already-committed response (such as an active SSE stream) hits the drain deadline, aborting the stream intentionally produces framework `ERROR` logs from Spring WebFlux and Reactor Netty; uncommitted requests return HTTP `504` without those errors. When drain is enabled, every request carries a response guard, so `NettyHttpClientPlugin` uses the generic response-header copy instead of the native fast path.

## 3. Kubernetes Deployment, HPA v2, and KEDA (`EXTERNAL` Mode)

### Production Deployment Checklist

| Practice | Configuration and Verification |
| --- | --- |
| Wait for initial route sync | Set `shenyu.sync.websocket.initial-sync-readiness: true` using `SHENYU_SYNC_WEBSOCKET_INITIALSYNCREADINESS: "true"` (canonical Spring Boot spelling; `SHENYU_SYNC_WEBSOCKET_INITIAL_SYNC_READINESS` also binds). Without it, new Pods can serve traffic before routes arrive. Once synced, readiness stays `UP` even if Admin later restarts. |
| Delay `SIGTERM` with `preStop` | Kubernetes updates EndpointSlices and sends `SIGTERM` concurrently. Add a `preStop` sleep (for example `10s`) and set `terminationGracePeriodSeconds` strictly greater than `preStop + spring.lifecycle.timeout-per-shutdown-phase` plus margin for other shutdown phases and cleanup (for example `10s + 30s + 20s = 60s`). Native `preStop.sleep` is beta (default-on) in Kubernetes `1.30–1.33` and stable from `1.34`. |
| Verify `websocketSync` probe | Unknown gateway paths still return HTTP `200` with business code `-107`, so a typo in `readinessProbe` or missing health-probe config passes silently. Bootstrap enables `show-details: always`, so `/actuator/health/readiness` returns component details. Confirm the `websocketSync` component is present and that a fresh Pod transitions from non-2xx before initial sync to `UP` afterward. |
| Disable Service link env vars | Set `enableServiceLinks: false` on gateway and Admin Pods so Kubernetes Service env vars (such as `SHENYU_BOOTSTRAP_*`) do not collide with Spring Boot relaxed binding. |
| Size JVM heap and direct memory | Override the image's `-Xms2g -Xmx2g` inside a `2Gi` container limit (for example `-Xms1g -Xmx1g -XX:MaxDirectMemorySize=256m`) so heap and Netty direct buffers leave headroom for metaspace and threads. |
| Handle cAdvisor timestamps | Prefer `EXTERNAL` mode with HPA v2, which reads CPU from `metrics-server` and avoids Prometheus cAdvisor lookback retention. In `ADMIN` mode with `source-freshness-mode: strict`, enable `track_timestamps_staleness: true` on the cAdvisor scrape job (Prometheus `>= 2.48.0`) so deleted Pods do not hold scale-down for up to `5m`. Applies only to samples scraped after enabling it. |

### Example Manifests

All manifests live under `shenyu-examples/shenyu-examples-http/k8s/autoscaling/`:

| File | Purpose | Key Notes |
| --- | --- | --- |
| `shenyu-gateway-deployment-graceful.yml` | Gateway Deployment | Uses `apache/shenyu-bootstrap:<pinned-tag-or-digest>` (replace with a release/digest containing `#8071`). Configures `enableServiceLinks: false`, `SHENYU_SYNC_WEBSOCKET_INITIALSYNCREADINESS=true`, `preStop`, graceful shutdown, probes, and `:8090` metrics port. |
| `prometheus-adapter-rules.yml` | Prometheus Adapter rules (`>= 0.11.x`) | Exposes `shenyu_gateway_requests_inflight`, `shenyu_gateway_streams_active`, and `shenyu_httpclient_pool_pending_acquires` using the Kind-verified `sum(<<.Series>>{<<.LabelMatchers>>}) by (<<.GroupBy>>)` shape. |
| `shenyu-gateway-hpa.yml` | Kubernetes `autoscaling/v2` HPA | Multi-metric scaling on inflight requests, active streams, pool pending acquires, and CPU (`minReplicas: 2`, `maxReplicas: 10`, `300s` scale-down stabilization). |
| `shenyu-gateway-keda-scaledobject.yml` | Optional KEDA `ScaledObject` (`keda.sh/v1alpha1`) | Alternative to Adapter + standalone HPA. Sets `ignoreNullValues: "false"` on every Prometheus trigger. |

> **Important caveats on terminating Pods and missing metrics:**
> - **Terminating Pods:** Kubernetes HPA `Pods` calculations discard Pods carrying a `deletionTimestamp`, even if the Adapter returns their stream samples. KEDA's Prometheus `sum(...)` continues to count terminating Pods while scraped. Neither guarantees a specific live session survives scale-down.
> - **Optional drain filter (advanced):** Operators who guarantee `shenyu_gateway_draining` is always scraped may append `and on(namespace, pod) (shenyu_gateway_draining == 0)` to request and pool queries to exclude draining Pods. If `shenyu_gateway_draining` is missing on a Pod, the join drops that Pod's sample.
> - **KEDA `ignoreNullValues: "false"`:** Turns an **empty** query result into a scaler error instead of treating it as zero load. It does not detect partial Pod series loss inside `sum(...)`.

### Wiring Order

1. Create the `shenyu` namespace, deploy `shenyu-admin` (with `shenyu.k8s.scale.controller=EXTERNAL`) and its Service, and create a sync-token Secret if WebSocket token verification is enabled.
2. Add the Prometheus `shenyu-gateway` scrape job above (attaching `namespace` and `pod` labels) and verify targets are `UP`.
3. Set `image` and `SHENYU_SYNC_WEBSOCKET_URLS` in `shenyu-gateway-deployment-graceful.yml`, apply it, create a matching `Service/shenyu-bootstrap` on port `9195`, and verify `/actuator/health/readiness` reports `websocketSync` as `UP`.
4. Choose **one** external autoscaler:
   - **HPA v2:** Load `prometheus-adapter-rules.yml` into `prometheus-adapter` (applying the `ConfigMap` alone does not activate it; with the `prometheus-community/prometheus-adapter` Helm chart, point `rules.existing` to the ConfigMap or copy entries into `rules.custom` with `rules.default: false`). Verify `custom.metrics.k8s.io/v1beta1` serves the three metrics, then apply `shenyu-gateway-hpa.yml`.
   - **KEDA:** Update `serverAddress` if needed and apply `shenyu-gateway-keda-scaledobject.yml`.

### Verified Stack Versions

| Component | Tested Version |
| --- | --- |
| Kubernetes / Kind | `v1.35.8` on `kind v0.33.0` (1 control-plane, 2 workers, API audit logging enabled) |
| Prometheus | `v3.13.7` |
| `prometheus-adapter` | `v0.12.0` |
| `metrics-server` | `v0.9.2` |
| KEDA | `2.21.2` with Kubernetes `v1.35.8` (see KEDA's [compatibility matrix](https://keda.sh/docs/2.21/operate/cluster/#kubernetes-compatibility) for other pairs) |
| PostgreSQL | `16-alpine` |

## 4. Admin-Managed Scaling (`ADMIN` Mode)

Use `ADMIN` mode only when managing replicas via `shenyu-admin` (`shenyu.k8s.scale.controller=ADMIN`, or omitted with `enabled=true`). No database schema changes are required.

### Bounds, Stabilization, and API Credentials

Configure these properties in `shenyu-admin/src/main/resources/application.yml`:

| Property | Default | Effect |
| --- | --- | --- |
| `shenyu.k8s.scale.min-replicas` | `1` | Effective lower replica bound (clamped to `>= 1`). |
| `shenyu.k8s.scale.max-replicas` | `0` | Explicit upper bound for fixed/time-window policies (`0` = uncapped above `min-replicas`). Dynamic scaling defaults to `20` when `<= 0` and is always raised to at least `effectiveMinReplicas`. |
| `shenyu.k8s.scale.scale-up-stabilization-ms` | `60000` | Cooldown after a successful `SCALE_UP` before another `SCALE_UP` fires. |
| `shenyu.k8s.scale.scale-down-stabilization-ms` | `300000` | Cooldown between `SCALE_DOWN` actions. |
| `shenyu.k8s.scale.startup-grace-ms` | `120000` | Cold-start and post-scale-up grace window (also armed by external fixed/time-window applies) blocking immediate `SCALE_DOWN`. |
| `shenyu.k8s.scale.max-metric-staleness-ms` | `60000` | Flags responses older than this window (or `> 60s` ahead of local clock) as stale. Vetoes `SCALE_DOWN` only; `0` disables age checks but not future-skew checks. |

- **Replica step semantics:** Dynamic `SCALE_DOWN` decrements by `1` toward `min-replicas`, so starting above `max-replicas` may take multiple ticks. Dynamic `SCALE_UP` clamps `currentReplicas + 1` to `[min-replicas, max-replicas]`, so starting below `min-replicas` may add multiple replicas in one write.
- **Multi-rule rounds:** All enabled rules evaluate together each tick, with `SCALE_UP` taking priority over `SCALE_DOWN` and at most one scaling write per tick. In-flight ticks are fenced against policy transitions and stop events.
- **Readiness gate & optimistic locking:** Before dynamic `SCALE_DOWN`, `KubernetesScaler` calls `readNamespacedDeployment` and skips scaling during unobserved, rolling, unreconciled, or unready states. It propagates `resourceVersion` and `uid` into `replaceNamespacedDeploymentScale` so concurrent changes fail with `409 Conflict`.
- **Explicit API credentials:** `shenyu-admin` constructs `AppsV1Api` via `Config.fromToken(apiServer, token, true)` and reads `caCertPath` directly. It does **not** auto-discover in-cluster ServiceAccount files. Set `shenyu.k8s.deployment.apiServer`, `token`, and `caCertPath` explicitly (for example `https://kubernetes.default.svc`, a ServiceAccount token Secret, and `/var/run/secrets/kubernetes.io/serviceaccount/ca.crt`).

### Pod Regex Matching, Long Deployment Names, and RBAC

Rule templates support positional arguments: `%1$s` (`deployment.namespace`), `%2$s` (raw `deployment.name`), and `%3$s` (resolved Pod regex matcher). Built-in queries use `namespace='%1$s', pod=~'%3$s'`.

| Deployment Name Length | How `%3$s` Resolves | Failure / Edge Behavior |
| --- | --- | --- |
| `<= 46` characters | `<escapedDeploymentName>-[a-z0-9]{1,10}-[a-z0-9]{5}` | Isolates prefix-overlapping Deployments (for example `gateway` vs `gateway-canary`) and StatefulSets (`gateway-foo-0`). Sibling workloads matching the same suffix pattern still match. |
| `> 46` characters | Paginated `listNamespacedPod` filtered by Deployment label selector (`limit=500`, `100`-page cap) once per tick (`monitor-interval`, default `10s`), returning `pod1|pod2|...` | Excludes terminal `Succeeded`/`Failed` Pods while keeping terminating Pods to match the short-name branch. Switches `GET` to `POST /api/v1/query` (`application/x-www-form-urlencoded`) when the encoded URL exceeds `2048` chars. Zero active owned Pods returns `null`; lookup/RBAC failure logs a rate-limited `WARN` and falls back to `<escapedPrefixUpTo58Chars>.*` so urgent `SCALE_UP` keeps working. |

- Templates using `%3$s` must use explicit positional specifiers (`%1$s`, `%2$s`, `%3$s`) throughout; mixing `%s` or `%<s` fails closed with a rate-limited `WARN`.
- Custom templates without `%3$s` keep legacy 2-argument formatting (`String.format(template, namespace, deploymentName)`). Operators maintaining custom `application.yml` files should migrate `pod=~'%s.*'` to `namespace='%1$s', pod=~'%3$s'`.

Required Admin RBAC:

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
  # Required only when deployment.name > 46 chars or block-scale-down-with-active-streams=true
  - apiGroups: [""]
    resources: ["pods"]
    verbs: ["list"]
```

### Active-Stream Scale-Down Guard

Opt in to prevent dynamic scale-down while long-lived SSE or WebSocket sessions remain active:

| Property | Default | Effect |
| --- | --- | --- |
| `shenyu.k8s.scale.block-scale-down-with-active-streams` | `false` | Enables Pod and active-stream verification before dynamic `SCALE_DOWN` (after Deployment readiness and `minReplicas` checks pass). |
| `shenyu.k8s.scale.max-active-streams-for-scale-down` | `0` | Maximum total active streams allowed across expected owned Pods (clamped to `>= 0`). Default `0` blocks scale-down while any stream is active. |

Fail-closed verification rules:

- **Label requirement:** Prometheus must attach `namespace` and `pod` labels to `shenyu_gateway_streams_active`. Missing labels keep dynamic scale-down blocked indefinitely.
- **Pod completeness:** Requires `pods/list` RBAC regardless of Deployment name length. Blocks while any non-terminal owned Pod is terminating within `deletionTimestamp + 60s`; overdue terminating Pods past `60s` log a rate-limited `WARN` and are ignored so stuck deletions do not wedge scaling. Active non-terminating owned Pod count must equal Deployment `spec.replicas`.
- **Per-Pod PromQL check:** Queries `shenyu_gateway_streams_active{namespace='<namespace>', pod=~'<pod1|pod2|...>', protocol=~'sse|websocket'}` (sorted, RE2-escaped; switches to `POST` above `2048` encoded chars). Appends `(time() - timestamp(...)) <= <max-metric-staleness-ms / 1000>` when `max-metric-staleness-ms > 0`. Deduplicates duplicate `(pod, protocol)` targets via `max` and requires fresh, finite, non-negative `sse` and `websocket` samples for every expected Pod with no warnings. Size `max-metric-staleness-ms >= 2x scrape_interval` (Prometheus's `1m` default sits on the `60000ms` boundary). Avoid `0`, which disables inline `timestamp(...)` filtering.
- **Cooldown & bypass:** Vetoes skip scaling without advancing `scale-down-stabilization-ms` and re-evaluate every `monitor-interval` (default `10s`). Fixed-replica and time-window actions (`scaleByNum`) bypass this guard.

### Rule Metric Source Freshness Guard

Prometheus `/api/v1/query` stamps response `value[0]` with evaluation time, not the underlying scrape timestamp, so response checks alone miss stale samples inside Prometheus's default `5m` lookback window. Admin supports companion source-age probes evaluated on dynamic `SCALE_DOWN` only:

| Property | Default | Effect |
| --- | --- | --- |
| `shenyu.k8s.scale.source-freshness-mode` | `off` | `off` skips rule-metric probes (preserving upgrade behavior); `best-effort` checks configured probes and warns/allows unconfigured metrics; `strict` vetoes when any enabled rule (including `NEUTRAL` rules with blank `minimum`) lacks a probe. |
| `shenyu.k8s.prometheus.request-timeout-ms` | `5000` | Overall ceiling (ms) capping each per-phase timeout below. Falls back to `5000` when `<= 0`; max `120000`. |
| `shenyu.k8s.prometheus.connect-timeout-ms` | `5000` | OkHttp connect timeout (ms), capped at `request-timeout-ms`. |
| `shenyu.k8s.prometheus.read-timeout-ms` | `5000` | OkHttp read timeout (ms), capped at `request-timeout-ms`. |
| `shenyu.k8s.prometheus.call-timeout-ms` | `5000` | OkHttp whole-call timeout (ms), capped at `request-timeout-ms`. |
| `shenyu.k8s.prometheus.freshness-queries.<metric>` | Built-in for `cpu_usage`, `memory_usage`, `request_count` | Companion PromQL returning oldest source sample age in seconds. Reuses `%1$s`/`%2$s`/`%3$s`, Pod discovery, and `GET`/`POST` handling. |

Key operational boundaries:

- **Use bare selectors:** Pass a bare instant vector selector (for example `shenyu_request_total{namespace='%1$s', pod=~'%3$s'}`) to `timestamp(...)`. Wrapping `rate(...)` returns evaluation time instead of sample time.
- **Scale-down only, fail-closed:** Probes run only after a tick selects `SCALE_DOWN` and passes cooldown/opposing-rule checks, never on `SCALE_UP`, and outside `ScaleObserver`'s state lock (cooldown is re-checked afterward). Checks distinct metric keys across all enabled rules—including `NEUTRAL` rules with blank `minimum`—and stops on the first veto. Setting `max-metric-staleness-ms <= 0` skips all rule-metric probes. Empty results, errors, warnings, response skew/staleness, negative/non-finite values, or ages `> max-metric-staleness-ms / 1000` veto without arming `scale-down-stabilization-ms`.
- **Stale samples vs missing series:** Probes catch lingering stale samples (such as explicit-timestamp cAdvisor series), **not** disappearing series from lost scrape targets (`StaleNaN`). Per-Pod completeness is handled separately by the active-stream guard.
- **Independent from active-stream guard:** `source-freshness-mode: off` governs rule-metric probes only. Inline `timestamp(...)` filtering inside `ActiveStreamsTelemetryClient` continues to follow `max-metric-staleness-ms > 0`.
- **cAdvisor restarts and deleted Pods:** cAdvisor attaches explicit timestamps (`honor_timestamps: true`, `track_timestamps_staleness: false` by default). Built-in `cpu_usage` and `memory_usage` probes use `time() - min(max by (pod) (timestamp(...)))` so in-Pod container restarts do not trigger false vetoes. Size `max-metric-staleness-ms >= 2x scrape_interval`. Without `track_timestamps_staleness: true` (Prometheus `>= 2.48.0`) or `honor_timestamps: false` on the cAdvisor scrape job, deleted Pods can pause dynamic `SCALE_DOWN` for up to `5m` (remove the `cpu_usage`/`memory_usage` entries under `freshness-queries` to opt out under `best-effort`).
- **Keep custom queries aligned:** When overriding `shenyu.k8s.prometheus.queries.<metric>`, update or remove the matching `freshness-queries.<metric>` entry so the probe checks the same series.
