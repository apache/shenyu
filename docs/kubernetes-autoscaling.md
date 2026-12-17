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
- Conditionally required (when `deployment.name` exceeds 46 characters): `list` on core `pods`.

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
  # Conditionally required when deployment.name > 46 chars
  - apiGroups: [""]
    resources: ["pods"]
    verbs: ["list"]
```
