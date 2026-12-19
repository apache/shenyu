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

Apache ShenYu exposes bounded Prometheus metrics for gateway request concurrency, long-lived stream sessions, draining state, and shared executor saturation when the `metrics` plugin is enabled.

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

> **Population note:** An active SSE or proxied WebSocket exchange can be counted in both `shenyu_gateway_requests_inflight` and `shenyu_gateway_streams_active`. Do not treat these gauges as disjoint populations or sum them together.

## Enabling Collection

| Configuration / Activation | Default | Effect |
| --- | --- | --- |
| `shenyu.metrics.enabled` (with Prometheus `metrics` plugin active) | `false` | Enables `PrometheusMetricsService`, registers `GatewayAutoscalingMetricsCollector`, and activates request/stream tracking hooks in `ShenyuWebHandler` and `WebSocketPlugin`. When disabled, tracking hooks are skipped on the hot path. |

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
