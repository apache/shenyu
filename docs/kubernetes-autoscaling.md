# Kubernetes Autoscaling and Graceful Draining Guide

This guide documents Apache ShenYu's standard gateway autoscaling metrics, mutually exclusive replica ownership between ShenYu Admin and Kubernetes autoscalers (HPA / KEDA), and safe scale-down coordination with graceful draining.

## 1. Mutually Exclusive Replica Ownership

Only **one** controller may write `Deployment/scale` replicas for a gateway Deployment:

| Ownership Mode | `shenyu.k8s.scale.controller` | `shenyu.k8s.scale.enabled` | Who Writes Replicas | Recommended For |
|---|---|---|---|---|
| Disabled | `DISABLED` (or omitted) | `false` | None (static Deployment) | Non-K8s or static clusters |
| External (HPA / KEDA) | `EXTERNAL` | `false` or `true` (Admin ignores writes) | Kubernetes HPA v2 **or** KEDA (not both) | Production Kubernetes clusters |
| Admin-Managed | `ADMIN` (or omitted) | `true` | `shenyu-admin` (`KubernetesScaler`) | Legacy Admin-driven policy setups |

> **Important**: Never run `shenyu-admin` in `ADMIN` mode alongside a Kubernetes HPA or KEDA `ScaledObject`, and never deploy both a standalone `HorizontalPodAutoscaler` and a KEDA `ScaledObject` targeting the same Deployment.

## 2. Standard Gateway Autoscaling Metrics

Enable the existing Prometheus exporter on `shenyu-bootstrap`:

```yaml
shenyu:
  metrics:
    enabled: true
    name: prometheus
    host: 0.0.0.0
    port: 8090
```

The built-in `GatewayAutoscalingMetricsCollector` exports the following strictly bounded metrics on port `8090` (no `micrometer-registry-prometheus` dependency required):

| Metric Name | Type | Labels (Bounded) | Description |
|---|---|---|---|
| `shenyu_gateway_requests_inflight` | Gauge | none | Active gateway requests currently executing in `ShenyuWebHandler` |
| `shenyu_gateway_streams_active` | Gauge | `protocol` (`sse`, `websocket`) | Active long-lived SSE and WebSocket sessions (both series always emitted, including `0`) |
| `shenyu_gateway_draining` | Gauge | none (`0` / `1`) | `1` when the instance has entered graceful draining, `0` when serving |
| `shenyu_gateway_threadpool_active_threads` | Gauge | `pool` (`shared`) | Active worker threads in the data-plane shared executor |
| `shenyu_gateway_threadpool_max_threads` | Gauge | `pool` (`shared`) | Configured maximum threads in the shared executor |
| `shenyu_gateway_threadpool_queue_size` | Gauge | `pool` (`shared`) | Queued task backlog in the shared executor |
| `shenyu_gateway_threadpool_rejected_total` | Counter | `pool` (`shared`) | Cumulative rejected executions in the shared executor |
| `shenyu_httpclient_pool_pending_acquires` | Gauge | `pool` (default + configured `pool-groups`) | Current requests queued inside Reactor Netty's pool waiting for a connection (`ConnectionPoolMetrics.pendingAcquireSize()`, excluding connect/TLS time) |
| `shenyu_httpclient_pool_max_connections` | Gauge | `pool` | Configured maximum connections per pool |
| `shenyu_httpclient_pool_max_pending_acquires` | Gauge | `pool` | Configured maximum pending acquires per pool |
| `shenyu_httpclient_pool_acquire_total` | Counter | `pool`, `outcome` (`success`, `timeout`, `rejected`, `cancelled`, `error`) | Cumulative connection acquisition outcomes (`PoolAcquirePendingLimitException` is reported as `rejected`) |

Logging queue saturation continues to be exported by `LoggingQueueMetricsCollector` (`shenyu_logging_queue_size`, `shenyu_logging_queue_capacity`, `shenyu_logging_queue_dropped_total`).

## 3. Graceful Shutdown and Drain Coordination

When Kubernetes terminates a gateway Pod during scale-down or rollout:

1. `preStop` sleeps (e.g., `10s`) while EndpointSlice / Ingress controllers stop routing new traffic.
2. Spring triggers `SmartLifecycle` shutdown in descending phase order:
   - Spring Boot's web-server context shutdown publishes `ReadinessState.REFUSING_TRAFFIC` (flipping the native `readiness` probe to `OUT_OF_SERVICE` while leaving `liveness` unaffected), and `GatewayDrainLifecycle` (`phase = Integer.MAX_VALUE`) immediately sets `shenyu_gateway_draining = 1` before web-server draining starts.
   - Spring Boot's `WebServerGracefulShutdownLifecycle` (`Integer.MAX_VALUE - 1024`) drains active HTTP/streaming requests up to `spring.lifecycle.timeout-per-shutdown-phase`.
   - `ShenyuThreadPoolExecutorDestructor` (`Integer.MAX_VALUE - 4096`) shuts down the shared data-plane thread pool on context close strictly **after** web server draining finishes, while remaining recoverable across ordinary `ApplicationContext.stop()` / `start()` restarts.
3. Size `terminationGracePeriodSeconds` strictly greater than `preStop + spring.lifecycle.timeout-per-shutdown-phase` (for example: `10s + 30s + 20s margin = 60s`).

## 4. Admin Scaling Safety Guards (`shenyu.k8s.scale.*`)

When operating in `ADMIN` mode, configure safety bounds in `shenyu-admin/src/main/resources/application.yml` (no database schema changes required):

- `min-replicas` (default `1`) and `max-replicas` (default `0`, meaning explicit fixed/time-window policies are uncapped above `min-replicas`, while dynamic policy `3` defaults to a `20`-replica ceiling unless a positive `max-replicas` is configured): replica bounds enforced by `KubernetesScaler`. Dynamic `SCALE_UP` caps at `max-replicas` (restoring `min-replicas` if currently below it), while dynamic `SCALE_DOWN` reduces by at most 1 replica per tick down to `min-replicas` without jumping straight down to `max-replicas` when current replicas exceed it.
- `scale-up-stabilization-ms` (default `60000`), `scale-down-stabilization-ms` (default `300000`), `startup-grace-ms` (default `120000`): cooldown and cold-start protection windows.
- `max-metric-staleness-ms` (default `60000`): flags Prometheus responses whose returned timestamp (`value[0]`) lags the local clock beyond this window (or leads by more than `60s`) as stale in `ScaleObserver`, failing safe to `HOLD` on `SCALE_DOWN` while still allowing urgent `SCALE_UP` on finite values. Multi-series instant vectors are rejected as incomplete, whereas responses carrying non-empty Prometheus `warnings` log a `WARN` and are treated as degraded in `ScaleObserver` (vetoing `SCALE_DOWN`, including `active_streams` guard checks, while still allowing conservative `SCALE_UP` on finite values; custom average/ratio/inverted PromQL may overestimate under partial responses). When source scrape freshness is enforced, configure `max-metric-staleness-ms` to at least `2x` your Prometheus `scrape_interval` so normal scrape jitter does not trip the guard. Note that cAdvisor metrics (such as `container_cpu_usage_seconds_total` and `container_memory_usage_bytes`) carry explicit client timestamps, so deleted or restarted Pods can keep lingering stale series in instant queries until `--query.lookback-delta` expires; if that blocks scale-down unnecessarily under shortened stabilization windows, enable `track_timestamps_staleness: true` with `honor_timestamps: true` on the cAdvisor scrape job (Prometheus `v2.48.0+`) or set `source-freshness-mode: off`.
- `source-freshness-mode` (default `best-effort`): controls how dynamic `SCALE_DOWN` checks the underlying Prometheus sample age (`timestamp(...)`) in addition to the response `value[0]` check (because `/api/v1/query` stamps `value[0]` with evaluation time and defaults `--query.lookback-delta` to 5 minutes). Setting `max-metric-staleness-ms <= 0` disables all staleness checks.
  - `best-effort` (default): **rule queries** (`cpu_usage`, `memory_usage`, `request_count`, `inflight_requests`, custom rule PromQL) in a supported shape or with a verified `timestamp(...)` / `last_over_time(...)` bound are checked against source age; queries that cannot be rewritten or bounded run as written under the response-timestamp check and log a single `WARN` per query. Opt-in `active-streams-query` (when `block-scale-down-with-active-streams=true`) remains **strict** whenever `source-freshness-mode != off` so stale zero-stream samples never silently authorize scale-down.
  - `strict`: any rule query or `active-streams-query` whose source freshness cannot be enforced or verified vetoes dynamic `SCALE_DOWN` (`HOLD`).
  - `off`: skips source-freshness query rewriting and rule re-checks for both rule metrics and `active-streams-query`; only response-timestamp and `warnings` checks apply.
  - **Supported shapes for automatic source-freshness rewriting**: a bare selector; `sum|max|min|avg|count(selector)`; those aggregations wrapping `rate|irate|increase(selector[range])`; or those aggregations wrapping `a and on(...) (b <op> number)`. Queries that already include an un-bypassed top-level `and [on()] (max(time() - timestamp(<selector>)) <= N)` guard (where `<selector>` is a bare instant vector selector because Prometheus returns evaluation time for computed expressions, `N <= max-metric-staleness-ms / 1000`, and no top-level `or` / `unless` is present) or `last_over_time(selector[range])` (with `range <= max-metric-staleness-ms`) are accepted unchanged.
  - **Unsupported shapes**: arithmetic between aggregations (ratios), `histogram_quantile(...)`, aggregations with `by`/`without`, `unless`/`or` chains, `last_over_time` with a longer range, or `timestamp(...)` guards exceeding `max-metric-staleness-ms`. For custom ratio/quantile rules under `strict`, or for custom `active-streams-query`, append an explicit verified guard (notice positional placeholders `%1$s` / `%2$s` because `PrometheusMetricsProvider` formats templates with `String.format(template, namespace, deploymentName)`, and align `60` with `max-metric-staleness-ms / 1000`):
    ```promql
    (sum(rate(http_server_errors_total{namespace='%1$s', pod=~'%2$s.*'}[1m]))
     / sum(rate(http_server_requests_total{namespace='%1$s', pod=~'%2$s.*'}[1m])))
    and on() (max(time() - timestamp(http_server_requests_total{namespace='%1$s', pod=~'%2$s.*'})) <= 60)
    ```
- `block-scale-down-with-active-streams` (default `false`, opt-in), `max-active-streams-for-scale-down` (default `0`), and `active-streams-query` (omitted/blank by default):
  - **Built-in per-Pod completeness check (default when `active-streams-query` is omitted/blank)**: Before writing a dynamic `SCALE_DOWN`, `DeploymentPodDiscovery` enumerates active non-terminal (`Succeeded`/`Failed` excluded) Pods in the target namespace matching both `deployment.spec.selector` and `ReplicaSet` `ownerReference` (`<deploymentName>-<pod-template-hash>`). If any owned Pod is currently `Terminating` within `deletionTimestamp + 60s`, Admin skips the round's scale-down (overdue terminating Pods beyond `deletionTimestamp + 60s` log a rate-limited `WARN` and no longer deadlock scale-down); note that scale-down cadence is bounded by `terminationGracePeriodSeconds`. Admin then runs a single namespace query `shenyu_gateway_streams_active{namespace='<ns>', protocol=~'sse|websocket'}` (without embedding Pod names) with per-series `timestamp(...)` freshness filtering (when `source-freshness-mode != off`), deduplicates by `(pod, protocol)` using `max`, and requires both `sse` and `websocket` samples for **every** active owned Pod. Any missing Pod/protocol or failed/403 Pod lookup vetoes scale-down fail-closed (`HOLD`).
  - **Custom `active-streams-query`**: Setting a non-blank custom PromQL template disables built-in per-Pod completeness verification and logs a startup `WARN` because `sum(...)` over healthy Pods can still evaluate to `0` when individual Pods fail scraping. Use explicit `timestamp(...)` bounds when keeping `source-freshness-mode` enabled.
  - **Upgrade note**: Keep `block-scale-down-with-active-streams=false` until gateways are upgraded with `shenyu.metrics.enabled=true` and `namespace`/`pod` labels are scraped, or if your gateway intentionally holds permanent WebSocket/SSE connections; if your Prometheus scrape config omits `namespace`/`pod` or renames those labels, built-in per-Pod completeness verification treats every Pod as missing and continuously vetoes dynamic `SCALE_DOWN` (either relabel to `namespace`/`pod` or configure a custom `active-streams-query`, which disables completeness verification). When enabled (`true`), `active_streams > threshold` (`INFO` log) or missing/incomplete/stale telemetry (`WARN` log) vetoes dynamic `SCALE_DOWN`.
- **Deployment prefix isolation, long Deployment names, and POST queries**:
  - Default `shenyu.k8s.prometheus.queries.*` rules in `shenyu-admin/src/main/resources/application.yml` tighten `pod=~'%s.*'` to `pod=~'%s-[a-z0-9]{1,10}-[a-z0-9]{5}'` so prefix-overlapping Deployments (for example `gateway` vs `gateway-canary`) or StatefulSets (`gateway-foo-0`) do not interfere. Note that prefix-overlapping `DaemonSet` or `Job` Pods (for example `gateway-agent-x7k2p` or `gateway-migrate-abcde`) can still match this pattern for rule metrics, whereas built-in active-stream scale-down protection filters strictly by ReplicaSet `ownerReference` and is unaffected. **Upgrade note**: operators maintaining their own copy of `application.yml` must manually update existing `pod=~'%s.*'` rules to take advantage of the tighter pattern.
  - Because Kubernetes truncates ReplicaSet Pod-name prefixes beyond 58 characters, Deployment names longer than **46 characters** automatically resolve actual owned Pod names (`pod=~'pod1|pod2|...'`, cached once per evaluation tick via `DeploymentPodDiscovery`, and switching Prometheus requests from `GET` to `POST /api/v1/query` with `application/x-www-form-urlencoded` when the query exceeds `2048` characters). If Kubernetes explicitly reports zero active owned Pods, rule evaluation yields `null`; if Kubernetes lookup fails or lacks `pods/list` RBAC, Admin logs a rate-limited `WARN` and falls back to prefix matching (`pod=~'<escapedPrefixUpTo58Chars>.*'`) so urgent `SCALE_UP` is never blocked.
- **Required Admin RBAC when `block-scale-down-with-active-streams=true` or Deployment names > 46 chars**:
  ```yaml
  apiVersion: rbac.authorization.k8s.io/v1
  kind: Role
  metadata:
    name: shenyu-admin-autoscaler
    namespace: shenyu
  rules:
    - apiGroups: ["apps"]
      resources: ["deployments"]
      verbs: ["get"]
    - apiGroups: ["apps"]
      resources: ["deployments/scale"]
      verbs: ["get", "update"]
    - apiGroups: [""]
      resources: ["pods"]
      verbs: ["list"]
  ```
- **DeploymentStatus gate & optimistic concurrency**: Before every dynamic `SCALE_DOWN`, `KubernetesScaler` reads the Deployment once (`readNamespacedDeployment`), skips scale-down if `observedGeneration < generation`, `status.replicas > spec.replicas`, `updatedReplicas < spec.replicas`, `readyReplicas < spec.replicas`, or `unavailableReplicas > 0`, and propagates the read `resourceVersion` and `uid` into `replaceNamespacedDeploymentScale` so concurrent rollouts or external replica changes fail with `409 Conflict` instead of being overwritten. Note that Kubernetes excludes deleting (`Terminating`) Pods from active `status.replicas`, so this gate catches Deployment transition states rather than guaranteeing all terminating Pods have finished draining.

## 5. Examples and Tested Versions

Example manifests live under `shenyu-examples/shenyu-examples-http/k8s/autoscaling/`:

- `shenyu-gateway-deployment-graceful.yml`: Gateway Deployment with graceful shutdown, probes, and `:8090` Prometheus scraping.
- `prometheus-adapter-rules.yml`: Custom-metrics rules for `prometheus-adapter >= 0.11.x`.
- `shenyu-gateway-hpa.yml`: Multi-metric Kubernetes `autoscaling/v2` HPA (Kubernetes `>= 1.26`).
- `shenyu-gateway-keda-scaledobject.yml`: Optional KEDA `>= 2.12` (`keda.sh/v1alpha1`) alternative.
