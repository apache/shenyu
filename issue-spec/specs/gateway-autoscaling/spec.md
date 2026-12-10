# gateway-autoscaling

## Purpose

Define the long-lived behavior contract for standard gateway autoscaling metrics, single-writer replica ownership, Admin scaling guards, and scale-down coordination with graceful draining.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8071

## Requirements

### Requirement: Single-writer replica ownership

Only one selected controller MUST write Kubernetes Deployment replicas at a time. `shenyu.k8s.scale.controller` MUST support `DISABLED`, `EXTERNAL` (Kubernetes HPA or KEDA), and `ADMIN`. When `controller` is omitted, `shenyu.k8s.scale.enabled=false` MUST resolve to `DISABLED` and `shenyu.k8s.scale.enabled=true` MUST resolve to `ADMIN` for backward compatibility. When the resolved mode is `DISABLED` or `EXTERNAL`, ShenYu Admin MUST NOT create a write-enabled `AppsV1Api` scaling client or invoke `replaceNamespacedDeploymentScale`, even if `shenyu.k8s.scale.enabled=true` or scaling policies remain enabled in the database.

#### Scenario: External HPA or KEDA ownership suppresses Admin writes

- **WHEN** `shenyu.k8s.scale.controller` is `EXTERNAL` and `shenyu.k8s.scale.enabled` is `true`
- **THEN** Admin does not write Deployment replicas on fixed, time-window, or metric-driven scaling reconciliation and logs that scaling ownership belongs to an external controller

#### Scenario: Legacy Admin configuration remains compatible

- **WHEN** `shenyu.k8s.scale.controller` is omitted and `shenyu.k8s.scale.enabled` is `true`
- **THEN** Admin resolves ownership mode to `ADMIN` and preserves existing Admin-driven scaling activation

### Requirement: Bounded gateway autoscaling metrics

The gateway data plane MUST expose bounded Prometheus metrics on the existing metrics exporter without adding `micrometer-registry-prometheus` or creating circular module dependencies:
- `shenyu_gateway_requests_inflight` (Gauge, no labels) tracked at the outermost `ShenyuWebHandler.handle` subscription boundary with idempotent decrement on completion, error, and cancellation.
- `shenyu_gateway_streams_active` (Gauge, label `protocol` bounded to `sse` and `websocket`, always emitting both series including `0`) tracking SSE (`text/event-stream` responses via response commit hook until terminal signal) and WebSocket proxied sessions (from session start until session termination, independent of upgrade handshake completion or load-balancer strategy).
- `shenyu_gateway_draining` (Gauge, no labels, `0` serving / `1` draining).
- `shenyu_gateway_threadpool_active_threads`, `shenyu_gateway_threadpool_max_threads`, `shenyu_gateway_threadpool_queue_size`, and `shenyu_gateway_threadpool_rejected_total` (label `pool` bounded to the data-plane `shared` executor).
- `shenyu_httpclient_pool_pending_acquires` (actual pool wait queue depth via Reactor Netty `ConnectionPoolMetrics.pendingAcquireSize()`, or Micrometer gauges when `pool.metrics=true`), `shenyu_httpclient_pool_max_connections`, `shenyu_httpclient_pool_max_pending_acquires`, and `shenyu_httpclient_pool_acquire_total` (label `pool` bounded to default `"shenyu-proxy"` and configured `pool-groups`; label `outcome` bounded to `success`, `timeout`, `rejected`, `cancelled`, `error`), distinguishing `PoolAcquirePendingLimitException` as `rejected` and preserving existing Micrometer pool metrics when `pool.metrics=true`.

#### Scenario: Reactive cancellation and errors never leak in-flight or stream gauges

- **WHEN** an HTTP request, an SSE stream (`text/event-stream`), a WebSocket session, or an HTTP connection-pool acquisition completes, errors, or is cancelled by the downstream client
- **THEN** its gauge increments once on entry and decrements exactly once on termination, returning to zero when idle

#### Scenario: Connection pool saturation classifies rejections and timeouts

- **WHEN** HTTP client connection acquisition fails with `PoolAcquirePendingLimitException` or `TimeoutException` / `PoolAcquireTimeoutException`
- **THEN** `shenyu_httpclient_pool_acquire_total` increments with `outcome="rejected"` or `outcome="timeout"` respectively, and `shenyu_httpclient_pool_pending_acquires` returns to zero

### Requirement: Shared drain lifecycle coordination

The gateway MUST expose a lightweight shared drain state in `shenyu-common` (`serving` vs `draining`) wired to Spring graceful shutdown lifecycle:
- `GatewayDrainLifecycle` MUST implement `SmartLifecycle` at `phase = Integer.MAX_VALUE` (stopping before Spring Boot's `WebServerGracefulShutdownLifecycle` at `Integer.MAX_VALUE - 1024`) to mark the instance draining (`shenyu_gateway_draining == 1`); Spring Boot's web-server context shutdown already publishes `ReadinessState.REFUSING_TRAFFIC` prior to lifecycle shutdown so the native `readiness` probe flips to `OUT_OF_SERVICE` while leaving `liveness` unaffected without duplicate event publication.
- The shared data-plane thread pool (`ShenyuThreadPoolExecutor`) MUST NOT be shut down on `ContextClosedEvent`; its shutdown lifecycle MUST defer executor shutdown until its lower `SmartLifecycle` phase (e.g., `0` or `Integer.MAX_VALUE - 4096`) after `WebServerGracefulShutdownLifecycle` (`Integer.MAX_VALUE - 1024`) and `WebServerStartStopLifecycle` (`Integer.MAX_VALUE - 2048`) finish draining active requests, MUST leave the executor usable across recoverable `ApplicationContext.stop()` / `start()` restarts without shutting it down prematurely, and MUST shut down on `DisposableBean.destroy()` if the context closes while stopped.

#### Scenario: Graceful shutdown marks draining state before stopping work

- **WHEN** the gateway shutdown lifecycle stops
- **THEN** shutdown executes strictly in order: Spring Boot marks `REFUSING_TRAFFIC` on context close, `GatewayDrainLifecycle` (`Integer.MAX_VALUE`) sets `shenyu_gateway_draining` to `1`, Netty drains active requests, and only afterward does the lower-phase thread pool lifecycle shut down `ShenyuThreadPoolExecutor`

### Requirement: Admin scaling bounds, stabilization, staleness, deployment readiness, and active-stream veto

When Admin operates in `ADMIN` mode:
- Dynamic scaling MUST bound targets to `[minReplicas, maxReplicas]` with `minReplicas >= 1` and dynamic `maxReplicas` defaulting to `20` when omitted/`<= 0`, except dynamic `SCALE_DOWN` from above `maxReplicas` MUST step down by at most one replica per tick toward `minReplicas` (`max(minReplicas, currentReplicas - 1)`) without jumping straight down to `maxReplicas`, and dynamic `SCALE_UP` from below `minReplicas` MUST restore `minReplicas`; explicit fixed/time-window policies MUST enforce `>= minReplicas` and apply `<= maxReplicas` only when `maxReplicas > 0` is explicitly configured.
- Dynamic monitoring MUST evaluate all enabled rules together per tick (at most one scaling step per tick), prioritizing `SCALE_UP` over `SCALE_DOWN`, and fencing in-flight ticks against policy transitions and `stop()` via both epoch checks and an actuation barrier so stopping dynamic scaling waits for any in-flight Kubernetes write that already passed the epoch check.
- Missing, failed, or laggy/future-skewed Prometheus responses (`now - value[0] > maxMetricStalenessMs` or `value[0] - now > 60s`), as well as single-series responses carrying non-empty Prometheus `warnings`, MUST fail-safe to `HOLD` for `SCALE_DOWN` (including `active_streams` guard checks), while stale or warned finite samples MUST NOT block urgent `SCALE_UP`. Multi-series instant vectors MUST be rejected as incomplete.
- `shenyu.k8s.scale.source-freshness-mode` (default `best-effort`; `best-effort | strict | off`) controls Prometheus source scrape freshness enforcement before `SCALE_DOWN` when `maxMetricStalenessMs > 0`:
  - `best-effort` (default): for rule metrics, supported PromQL shapes are rewritten with `timestamp(...)` age bounds and explicit guards are accepted only when an un-bypassed `max(time() - timestamp(<selector>)) <= N` clause (over a bare instant vector selector) or bounded `last_over_time(...)` satisfies `N <= maxMetricStalenessMs / 1000`; queries that cannot be rewritten or verified fall back to the response-timestamp/warnings check with a one-time `WARN` (noting when an unverified custom `timestamp(...)` guard runs as written). Opt-in `activeStreamsQuery` (`blockScaleDownWithActiveStreams=true`) remains strict whenever mode is not `off`.
  - `strict`: any rule query or `activeStreamsQuery` whose source freshness cannot be rewritten or verified within `maxMetricStalenessMs` MUST fail-safe to `HOLD` for `SCALE_DOWN` (while stale or unprovable rules MUST NOT block urgent `SCALE_UP`).
  - `off`: skips source-freshness query rewriting and pre-scale-down rule source re-checks for both rule metrics and `activeStreamsQuery`; response-timestamp and warnings checks still apply.
- `SCALE_DOWN` MUST be blocked during `startupGraceMs` (after start or explicit/dynamic scale-up) and `scaleDownStabilizationMs` cooldown; `SCALE_UP` MUST respect `scaleUpStabilizationMs`, recording cooldown timestamps after actuation succeeds.
- `blockScaleDownWithActiveStreams` MUST default to `false` (opt-in) so existing clusters without upgraded gateway metrics or with persistent WebSocket/SSE connections are not unexpectedly blocked from scaling down; when enabled (`true`):
  - When `activeStreamsQuery` is omitted/blank (the default), Admin MUST perform built-in per-Pod completeness verification before writing dynamic `SCALE_DOWN`: enumerate Pods in the target namespace matching both `deployment.spec.selector` and ReplicaSet `ownerReference` (`<deploymentName>-<pod-template-hash>`), exclude `Succeeded`/`Failed` terminal Pods, block scale-down while any non-overdue `Terminating` Pod exists (up to `deletionTimestamp + 60s`; overdue terminating Pods log a rate-limited `WARN` and neither block nor count), verify the active Pod count equals `spec.replicas`, query `shenyu_gateway_streams_active{namespace='<ns>', protocol=~'sse|websocket'}` once without embedding Pod names (with per-series `timestamp(...)` bounds when `source-freshness-mode != off`), deduplicate by `(pod, protocol)` using `max`, and require fresh finite samples for both `sse` and `websocket` on every expected Pod. If Pod listing fails/lacks `pods/list` RBAC or any Pod/protocol is missing or stale, Admin MUST fail-safe downgrade `SCALE_DOWN` to `HOLD` and log at `WARN` level.
  - When a non-blank custom `activeStreamsQuery` is configured (supporting 0, 1, or 2 `%s` / `%1$s`/`%2$s` placeholders for `namespace` and `deploymentName`), Admin MUST log a startup `WARN` noting per-Pod completeness checks are disabled and evaluate `activeStreamsQuery` via `getFreshMetricDataByQuery` with `STRICT` freshness (unless `source-freshness-mode=off`).
  - If active streams exceed `maxActiveStreamsForScaleDown` (default `0`, non-negative), Admin MUST downgrade `SCALE_DOWN` to `HOLD` and log at `INFO` level.
  - Explicit operator-configured replica targets (fixed policy `1` and time-window policy `2`) are not vetoed by dynamic active-stream checks; they enforce `ADMIN` ownership, `[minReplicas, maxReplicas]` when `maxReplicas > 0` (else `>= minReplicas`), and rely on gateway graceful draining during Pod termination.
- Admin's built-in rule PromQL queries MUST default to strict Deployment Pod-name matching (`pod=~'%s-[a-z0-9]{1,10}-[a-z0-9]{5}'`) to isolate prefix-overlapping Deployments (e.g. `gateway` vs `gateway-canary`) and RE2-escape Deployment names, MUST resolve Deployment-owned active Pod names once per evaluation tick when the Deployment name exceeds `46` characters (switching to `POST /api/v1/query` form-urlencoded when query length exceeds `2048` characters, yielding `null` when Kubernetes explicitly reports zero active owned Pods, and falling back to escaped prefix matching `pod=~'<escapedPrefixUpTo58Chars>.*'` with rate-limited `WARN` when Kubernetes discovery is unavailable so urgent `SCALE_UP` stays operational), and MUST preserve custom PromQL placeholder semantics verbatim.
- On dynamic `SCALE_UP` and `SCALE_DOWN`, `KubernetesScaler` MUST propagate the read `resourceVersion` and `uid` into `replaceNamespacedDeploymentScale` so concurrent rollouts or external replica changes fail cleanly with `409 Conflict`.
- On `SCALE_DOWN`, `KubernetesScaler` MUST perform a single `readNamespacedDeployment(name, namespace, null)` call to read both `spec.replicas` (without a redundant `readNamespacedDeploymentScale` call) and Deployment readiness/stability status with full null-safe boxed field handling:
  - Guard `deployment == null || deployment.getSpec() == null || deployment.getSpec().getReplicas() == null || deployment.getStatus() == null` without unboxing NPE (skip scale-down and log `WARN`), and treat `null` `unavailableReplicas` / `updatedReplicas` / `readyReplicas` / `status.replicas` as `0`.
  - Skip scale-down (log `INFO` and return `false`) during expected transitions: `metadata.generation` is present and `status.observedGeneration` is null or `< metadata.generation`, `status.replicas > currentReplicas` (extra/unreconciled replicas still counted in Deployment status), or `status.updatedReplicas < currentReplicas`.
  - Skip scale-down (log `WARN` and return `false`) when no transition is in progress yet `status.readyReplicas < currentReplicas` or `status.unavailableReplicas > 0`, or when `readNamespacedDeployment` throws `ApiException`.

#### Scenario: Active streams exceeding threshold veto QPS-driven scale-down

- **WHEN** QPS drops below the scale-down minimum while `shenyu_gateway_streams_active` reports active streams greater than `maxActiveStreamsForScaleDown` (default `0`)
- **THEN** Admin downgrades `SCALE_DOWN` to `HOLD`, logs at `INFO` level, and does not reduce Deployment replicas

#### Scenario: Missing, stale, or warned active-stream metric fails safe with warning

- **WHEN** Admin evaluates `SCALE_DOWN` with `blockScaleDownWithActiveStreams=true` and the active-stream query fails, returns empty, returns a stale sample, or returns Prometheus `warnings`
- **THEN** Admin downgrades `SCALE_DOWN` to `HOLD`, logs at `WARN` level with a troubleshooting hint, and does not reduce Deployment replicas

#### Scenario: Unprovable custom rule PromQL respects source-freshness-mode

- **WHEN** a dynamic rule uses a custom PromQL expression (such as `sum(a) + sum(b)`) that cannot be rewritten and lacks a verified source-age guard
- **THEN** under default `source-freshness-mode=best-effort`, Admin logs one warning and falls back to executing the original expression with response-timestamp checks so `SCALE_DOWN` is not permanently blocked; under `source-freshness-mode=strict`, Admin downgrades `SCALE_DOWN` to `HOLD` while still permitting urgent `SCALE_UP`

#### Scenario: Active-stream guard rejects loose or bypassed custom source-age bounds

- **WHEN** `blockScaleDownWithActiveStreams=true`, `source-freshness-mode=best-effort`, `maxMetricStalenessMs=60000`, and `activeStreamsQuery` carries a looser `timestamp(...) <= 300` or `or`/`unless` clause
- **THEN** Admin refuses the unverified guard and downgrades `SCALE_DOWN` to `HOLD` instead of accepting a stale zero-stream sample

#### Scenario: Unobserved, rolling, unreconciled, or unready Deployment blocks scale-down

- **WHEN** Admin attempts `SCALE_DOWN` while `status.observedGeneration < metadata.generation`, `status.replicas > spec.replicas`, `status.updatedReplicas < spec.replicas`, `status.readyReplicas < spec.replicas`, or `status.unavailableReplicas > 0`
- **THEN** `KubernetesScaler` skips `replaceNamespacedDeploymentScale` after a single `readNamespacedDeployment` call, handles null status fields without throwing NPE, and logs the reason

#### Scenario: Healthy Deployment with null unavailableReplicas proceeds to scale-down

- **WHEN** Admin attempts `SCALE_DOWN` on a reconciled healthy Deployment where `unavailableReplicas` is `null`, `observedGeneration == generation`, and `status.replicas == updatedReplicas == readyReplicas == spec.replicas > minReplicas`
- **THEN** `KubernetesScaler` treats `unavailableReplicas` as `0` and scales down by one replica via `replaceNamespacedDeploymentScale`

#### Scenario: Burst scale-up respects maxReplicas and cooldown

- **WHEN** one or more enabled rules exceed `maximum` on a monitoring tick
- **THEN** Admin scales up by at most one replica per tick up to `maxReplicas`, enforces `scaleUpStabilizationMs`, and resets the post-scale-up cold-start grace window against immediate scale-down

### Requirement: Standard HPA v2 and optional KEDA examples

The repository MUST include documented Kubernetes Deployment graceful-shutdown, Prometheus Adapter custom-metric rules, `autoscaling/v2` HPA, and optional KEDA `ScaledObject` example manifests that explicitly declare prerequisites, tested versions, bounded metric labels, `minReplicas`, stabilization behavior, and single-writer ownership (`shenyu.k8s.scale.controller=EXTERNAL`).

#### Scenario: Examples enforce single-writer and long-stream safe autoscaling

- **WHEN** operators follow the provided HPA v2 or KEDA examples
- **THEN** Admin scaling is explicitly set to `EXTERNAL`, HPA/KEDA scales on multi-metric inputs including active streams and in-flight requests, and Deployment readiness/graceful shutdown aligns with Pod termination budgets
