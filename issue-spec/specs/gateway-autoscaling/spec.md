# gateway-autoscaling

## Purpose

Define the long-lived behavior contract for bounded gateway autoscaling metrics, graceful shutdown drain ordering, single-writer Admin scaling ownership and safety guards, and Kubernetes HPA v2 / KEDA examples.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9012 (tracking task: https://github.com/apache/shenyu/issues/8071)

## Requirements

### Requirement: Bounded gateway autoscaling metrics and shared drain lifecycle coordination

When `shenyu.metrics.enabled=true` (with `shenyu-spring-boot-starter-plugin-metrics` on the gateway classpath), the gateway data plane MUST expose the following bounded Prometheus metrics without adding `micrometer-registry-prometheus` or introducing circular module dependencies:

| Metric | Type | Labels (Bounded) | Contract |
| --- | --- | --- | --- |
| `shenyu_gateway_requests_inflight` | Gauge | *(none)* | Tracked at the outermost `ShenyuWebHandler.handle` subscription boundary with atomic idempotent decrement on completion, error, and cancellation. |
| `shenyu_gateway_streams_active` | Gauge | `protocol` (`sse`, `websocket`) | Always emits both series including `0`; tracks active SSE (`text/event-stream`) responses and proxied WebSocket sessions. |
| `shenyu_gateway_draining` | Gauge | *(none)* | `0` = serving, `1` = draining. |
| `shenyu_gateway_threadpool_active_threads` / `max_threads` / `queue_size` / `rejected_total` | Gauge / Counter | `pool` (`shared`) | Tracks registered data-plane shared executor pressure and rejections. |
| `shenyu_httpclient_pool_pending_acquires` / `max_connections` / `max_pending_acquires` | Gauge | `pool` | Tracks queued acquisitions and per-destination pool limits. |
| `shenyu_httpclient_pool_acquire_total` | Counter | `pool`, `outcome` (`success`, `timeout`, `rejected`, `cancelled`, `error`) | Tracks acquisition outcomes; preserves existing Micrometer pool metrics when `shenyu.httpclient.pool.metrics=true`. |

Graceful shutdown MUST execute strictly from highest `SmartLifecycle` phase to lowest:

| Phase | Component | Contract |
| --- | --- | --- |
| `Integer.MAX_VALUE` | `GatewayDrainLifecycle` | Sets `shenyu_gateway_draining` to `1` before web-server draining begins. |
| `Integer.MAX_VALUE - 1024` | `WebServerGracefulShutdownLifecycle` | Stops accepting new connections and drains active reactive requests. |
| `Integer.MAX_VALUE - 4096` | `ShenyuThreadPoolExecutorDestructor` | Keeps the shared executor usable across `ApplicationContext.stop()` / `start()` restarts; shuts down only on context close / `DisposableBean.destroy()` after draining finishes or times out. |

#### Scenario: Reactive cancellation and errors never leak in-flight or stream gauges

- **WHEN** an HTTP request, an SSE response (`text/event-stream`), a proxied WebSocket session, or an HTTP client pool acquisition completes, errors, or is cancelled downstream
- **THEN** its gauge increments once on entry and decrements atomically at most once on termination, returning to zero when idle

#### Scenario: HTTP client connection pool classifies rejections, timeouts, and cancellations

- **WHEN** connection acquisition fails with `PoolAcquirePendingLimitException`, timeout, or cancellation
- **THEN** `shenyu_httpclient_pool_acquire_total` increments with outcome `rejected`, `timeout`, or `cancelled` and pending acquire gauges remain bounded and accurate

#### Scenario: Graceful shutdown marks draining before stopping the web server or shared thread pool

- **WHEN** Spring context graceful shutdown triggers `SmartLifecycle` stop
- **THEN** `GatewayDrainLifecycle` (`Integer.MAX_VALUE`) marks `shenyu_gateway_draining` as `1` before Netty drains active traffic and only lower-phase lifecycle or `DisposableBean` destroy shuts down `ShenyuThreadPoolExecutor`

### Requirement: Single-writer Admin scaling ownership and fail-closed scale-down safety guards

Only one controller MUST write Kubernetes Deployment replicas at a time:

- **Ownership & API client**
  - `shenyu.k8s.scale.controller` supports `DISABLED`, `EXTERNAL` (HPA / KEDA), and `ADMIN`.
  - When omitted, `shenyu.k8s.scale.enabled=false` resolves to `DISABLED` and `enabled=true` resolves to `ADMIN`. Unrecognized values log a warning and resolve to `DISABLED`.
  - In `DISABLED` or `EXTERNAL` mode, Admin skips creating a write-enabled `AppsV1Api` client and never calls `replaceNamespacedDeploymentScale`.
  - Admin builds `AppsV1Api` explicitly from `shenyu.k8s.deployment.apiServer`, `token`, and `caCertPath` (no automatic in-cluster ServiceAccount discovery).
- **Replica bounds & round evaluation**
  - Dynamic scaling uses `effectiveMinReplicas >= 1` and `effectiveMaxReplicas = max(effectiveMinReplicas, maxReplicas > 0 ? maxReplicas : 20)`, issuing at most one write per tick.
  - Dynamic `SCALE_DOWN` writes `max(effectiveMinReplicas, currentReplicas - 1)` (starting above `effectiveMaxReplicas` may take multiple ticks). Dynamic `SCALE_UP` writes `clampDynamicReplicas(currentReplicas + 1)` (starting below `effectiveMinReplicas` may add multiple replicas in one write).
  - Explicit fixed and time-window policies enforce `>= effectiveMinReplicas` and apply `<= effectiveMaxReplicas` only when `maxReplicas > 0`.
  - Multi-rule ticks evaluate all enabled rules together (at most one scaling write per tick), prioritize `SCALE_UP` over `SCALE_DOWN`, and enforce `scaleUpStabilizationMs` (`60000`), `scaleDownStabilizationMs` (`300000`), and `startupGraceMs` (`120000`).
  - Missing, failed, multi-series, warned, stale (`> maxMetricStalenessMs`, default `60000`), or future-skewed (`> 60s`) Prometheus responses fail-safe `SCALE_DOWN` to `HOLD` without blocking urgent `SCALE_UP` on finite samples.
- **Deployment gate & optimistic locking**
  - Before dynamic `SCALE_DOWN`, `KubernetesScaler` reads the Deployment via `readNamespacedDeployment`, skips scaling during unobserved, rolling, unreconciled, or unready states (handling null status fields safely), and propagates `resourceVersion` and `uid` into `replaceNamespacedDeploymentScale` so concurrent updates fail with `409 Conflict`.
- **Default queries, Pod discovery & HTTP timeouts**
  - Default `queries.*` and `freshness-queries.*` in `shenyu-admin/src/main/resources/application.yml` use `shenyu_request_total` for `request_count` (matching `LabelNames.REQUEST_TOTAL`) and positional formatting `%1$s` (namespace), `%2$s` (raw Deployment name), and `%3$s` (resolved Pod regex matcher).
  - For names `<= 46` characters, `%3$s` expands to `<escapedName>-[a-z0-9]{1,10}-[a-z0-9]{5}`. For names `> 46` characters, paginated `listNamespacedPod` (selector-filtered, page size `500`, `100`-page cap) resolves owned Pods, switching `GET` to `POST /api/v1/query` above `2048` encoded characters.
  - Prometheus HTTP calls enforce bounded OkHttp timeouts (`connect-timeout-ms`, `read-timeout-ms`, `call-timeout-ms`), each capped at `request-timeout-ms` (default `5000`, max `120000`).
- **Source-freshness probes (opt-in)**
  - `shenyu.k8s.scale.source-freshness-mode` defaults to `off` (`off`, `best-effort`, `strict`).
  - Companion `freshness-queries.<metric>` probes (in seconds, without PromQL regex rewriting) run on dynamic `SCALE_DOWN` only, outside `ScaleObserver`'s `stateLock` (cooldown re-checked afterward under `stateLock`).
  - Checks distinct metric keys across all enabled rules—including `NEUTRAL` rules with blank `minimum`—and stops on the first veto.
  - Under `best-effort`, an unconfigured metric logs a warning and is allowed; under `strict`, it vetoes `SCALE_DOWN`. `max-metric-staleness-ms <= 0` skips rule-metric probes.
- **Active-stream scale-down guard (opt-in)**
  - `shenyu.k8s.scale.block-scale-down-with-active-streams` defaults to `false`.
  - When `true`, dynamic `SCALE_DOWN` requires `pods/list` RBAC, verifies owned non-terminal Pod completeness, and blocks while any owned Pod is terminating within `deletionTimestamp + 60s` (ignoring overdue terminating Pods past `60s` with a rate-limited `WARN`).
  - Queries `shenyu_gateway_streams_active{namespace='<ns>', pod=~'<pod1|pod2|...>', protocol=~'sse|websocket'}` (appending `(time() - timestamp(...)) <= <max-metric-staleness-ms / 1000>` when `max-metric-staleness-ms > 0`, independent of `source-freshness-mode`), requires fresh finite non-negative `sse` and `websocket` samples for every active owned Pod, and vetoes `SCALE_DOWN` when total active streams exceed `max-active-streams-for-scale-down` (default `0`).

#### Scenario: External ownership suppresses Admin replica writes

- **WHEN** `shenyu.k8s.scale.controller` is `EXTERNAL` while `shenyu.k8s.scale.enabled` is `true`
- **THEN** Admin skips creating write-enabled Kubernetes scaling clients and never calls `replaceNamespacedDeploymentScale`

#### Scenario: Active streams, stale source samples, unready Deployment, or incomplete Pod scrape samples veto scale-down

- **WHEN** dynamic `SCALE_DOWN` is evaluated with active streams exceeding threshold, an unready/rolling Deployment, missing/stale Pod stream samples, or (when `source-freshness-mode` is `best-effort` or `strict`) an expired companion source-age probe
- **THEN** Admin fail-safes to `HOLD` without reducing Deployment replicas or arming `scale-down-stabilization-ms`, while still allowing urgent `SCALE_UP`

### Requirement: Standard HPA v2, KEDA examples, documentation, and durable gateway autoscaling spec

The repository MUST provide and document:

- Single-writer ownership (`controller=EXTERNAL`) and gateway-side metrics activation (`shenyu.metrics.enabled=true`).
- Prometheus Kubernetes SD relabeling rules attaching `namespace` and `pod` labels.
- Graceful Pod startup and termination settings (`initial-sync-readiness`, `preStop`, `enableServiceLinks: false`, and `websocketSync` readiness verification).
- Standard `autoscaling/v2` HPA, Prometheus Adapter custom-metric rules, and optional KEDA `ScaledObject` manifests (with `ignoreNullValues: "false"` so empty query results error instead of reading as zero load; `sum(...)` does not detect partial series loss).
- Operator prerequisites, wiring order, tested versions, and this durable spec at `issue-spec/specs/gateway-autoscaling/spec.md`.

#### Scenario: Operator follows documented HPA v2 or KEDA manifests

- **WHEN** operators deploy the provided Kubernetes autoscaling examples
- **THEN** Admin writes remain disabled in `EXTERNAL` mode, Prometheus attaches `namespace` and `pod` labels, `initial-sync-readiness` and `preStop` protect Pod startup and termination, and scaling uses bounded active-stream and in-flight metrics aligned with Pod termination drain budgets

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9012#issuecomment-7560376940
- https://github.com/apache/shenyu/issues/9012#issuecomment-7560378358
- https://github.com/apache/shenyu/issues/9012#issuecomment-7560379877
