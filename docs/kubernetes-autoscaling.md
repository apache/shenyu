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

Apache ShenYu exposes bounded Prometheus metrics for gateway request concurrency and long-lived stream sessions when the `metrics` plugin is enabled.

## Exported Metrics

| Metric | Type | Labels | Description |
| --- | --- | --- | --- |
| `shenyu_gateway_requests_inflight` | Gauge | *(none)* | Active gateway requests currently executing in `ShenyuWebHandler`. |
| `shenyu_gateway_streams_active` | Gauge | `protocol` (`sse`, `websocket`) | Active long-lived SSE responses and proxied WebSocket sessions. |

## Enabling Collection

| Configuration / Activation | Default | Effect |
| --- | --- | --- |
| `shenyu.metrics.enabled` (with Prometheus `metrics` plugin active) | `false` | Enables `PrometheusMetricsService`, registers `GatewayAutoscalingMetricsCollector`, and activates request/stream tracking hooks in `ShenyuWebHandler` and `WebSocketPlugin`. When disabled, tracking hooks are skipped on the hot path. |

## Admin Tightened Pod Regex Matching and Long Deployment Names

When `shenyu-admin` evaluates built-in `shenyu.k8s.prometheus.queries.*` rules in `ADMIN` mode:

- Default queries tighten `pod=~'%s.*'` to `pod=~'%s-[a-z0-9]{1,10}-[a-z0-9]{5}'` and RE2-escape literal metacharacters in `deployment.name`, isolating prefix-overlapping Deployments (such as `gateway` vs `gateway-canary`) and StatefulSets (`gateway-foo-0`). Note that sibling workloads named `<deployment>-<up to 10 alnum>-<5 alnum>` (for example, a DaemonSet, Job, or bare ReplicaSet using that pattern) still match when `deployment.name` is `46` characters or fewer. Operators maintaining custom copies of `application.yml` should update existing `pod=~'%s.*'` queries to match, keeping `namespace` as the first placeholder (`%s` or `%1$s`) and using `%2$s` when repeating a built-in `pod` matcher (unsupported placeholder layouts or mixed quote characters are skipped fail-closed).
- Because Kubernetes truncates ReplicaSet Pod-name prefixes beyond 58 characters, Deployment names longer than **46 characters** resolve owned active Pod names once per tick (`shenyu.k8s.scale.monitor-interval`, default `10s`) via a paginated namespace-wide `listNamespacedPod` (`limit=500`) call (`pod=~'pod1|pod2|...'`), switching Prometheus requests from `GET` to `POST /api/v1/query` (`application/x-www-form-urlencoded`) when the encoded GET request URL exceeds `2048` characters; tune `monitor-interval` accordingly on large namespaces. Unlike the static regex branch (which matches any non-stale Pod including terminating Pods), Pod discovery excludes terminating Pods, so totals may read slightly lower during rolling updates on long Deployment names. If Kubernetes explicitly reports zero active owned Pods, rule collection returns `null`; if Kubernetes lookup fails or lacks `pods/list` RBAC, Admin logs a rate-limited `WARN` and falls back to prefix matching (`pod=~'<escapedPrefixUpTo58Chars>.*'`).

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

- **Kubernetes Pod completeness**: Before scaling down, Admin freshly enumerates owned Pods (`pods/list` RBAC required regardless of Deployment name length), blocks if any owned non-terminal Pod is still terminating within `deletionTimestamp + 60s` (overdue terminating Pods beyond `60s` are ignored with a rate-limited `WARN` so stuck deletions do not wedge scale-down forever), and requires the active owned Pod count to equal Deployment `spec.replicas`.
- **Single-query PromQL protocol completeness & freshness**: Admin queries `shenyu_gateway_streams_active{namespace='<namespace>', protocol=~'sse|websocket'}` (appending inline `time() - timestamp(...) <= max-metric-staleness-ms` and `timestamp(...) - time() <= 60s` filters whenever `max-metric-staleness-ms > 0`), deduplicates duplicate `(pod, protocol)` targets via `max`, and requires both `sse` and `websocket` samples for every expected Pod with no warnings and within freshness/future-skew limits. When this guard is enabled, set `max-metric-staleness-ms` significantly higher than your Prometheus `scrape_interval` (recommended `>= 2x`, because Prometheus defaults to `1m`, which otherwise sits on the boundary of the default `60000ms` staleness limit).
- **Cooldown preservation & manual override scope**: When the guard blocks a dynamic scale-down, Kubernetes scaling is skipped without advancing the scale-down stabilization window (re-evaluated on subsequent monitoring ticks). Fixed-replica and time-window actions do not consult the active-stream guard.
