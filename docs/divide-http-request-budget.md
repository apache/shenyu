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

# Admission timeout for ordinary HTTP routes

Declare the original paths dedicated to ordinary Divide HTTP traffic in the gateway configuration. The default is disabled. For example:

```yaml
shenyu:
  http-request-budget:
    timeout-millis: 500
    paths:
      - /orders/lookup
      - /orders/submit
```

A request for `/orders/lookup?id=7` gets 500 ms starting at gateway subscription. If the worker queue and a reactive front plugin consume 180 ms, connection acquisition, forwarding, retry backoff and response writing share the remaining 320 ms. A shorter HTTPRoute or transport timeout still takes effect. If the request remains queued for the entire budget, the gateway returns 504 and never forwards it. A subscribed reactive operation is cancelled. Synchronous code must cooperate with cancellation; the timer cannot forcibly stop it.

Paths are an exact match against the original escaped path before rewrites. Query parameters and request headers do not configure the budget. Path patterns and negative or unrepresentable timeouts are rejected. Zero milliseconds or an empty path list disables the feature. Restart the gateway after changing this bootstrap policy. Select dedicated ordinary HTTP endpoints only. If a path also serves WebSocket, AI Proxy or another protocol, leave it unlisted.

For a finite HTTP response, expiry before commitment returns 504. After commitment, expiry terminates the write and cancels the upstream operation. If the accepted final upstream headers identify an SSE or NDJSON response, the shared timer ends at those headers. Stream-specific timeouts continue to apply. A call without deadline propagation metadata works identically; the gateway does not propagate a deadline across the network.

## Monitor budget exhaustion

The meter `shenyu.shared.http.budget.exhausted` counts each shared expiry once, including expiry before any plugin starts. It has no route or request labels. Earlier component timeouts have their own outcome.

The packaged HTTP gateway exposes `health` and `info` by default. Add `metrics` to the Actuator web exposure list in your gateway configuration:

```yaml
management:
  endpoints:
    web:
      exposure:
        include: health,info,metrics
```

Read the counter at `/actuator/metrics/shenyu.shared.http.budget.exhausted`. If you build a gateway with `io.micrometer:micrometer-registry-prometheus` on the runtime classpath, add `prometheus` to the same exposure list and scrape `/actuator/prometheus` for `shenyu_shared_http_budget_exhausted_total`.
