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

# Shared HTTP time budget for Divide

Set `sharedRequestTimeout` on a Divide rule to charge elapsed time from gateway admission to the ordinary HTTP request. Use an integer in milliseconds. Omit the field or set it to zero to keep the existing timeout behavior. Admin and the gateway reject negative, fractional and out-of-range values.

For example, this rule allows 500 ms for one logical request, including its upstream retries:

```json
{"sharedRequestTimeout": 500, "timeout": 250, "retry": 1}
```

If the gateway worker queue and earlier plugins consume 180 ms, Divide starts with approximately 320 ms left. The first upstream attempt still has its own 250 ms limit. Connection acquisition, retry backoff and subsequent attempts all consume the remaining shared time. The rule becomes known at matching time. If earlier work takes 600 ms, Divide returns HTTP 504 before contacting the upstream. The rule cannot interrupt a plugin that has not yet reached Divide.

For an ordinary response, the shared budget covers the response write. Expiry before commitment returns HTTP 504. After commitment, the gateway terminates the write and cancels the upstream work. For an accepted upstream response with an SSE or NDJSON content type, the shared budget covers its final headers. The stream body then follows its existing limits. WebSocket sessions and the AI Proxy engine retain their own timing contracts.

With metrics enabled, `shenyu_shared_http_budget_exhausted_total` counts requests that exhaust this shared budget. A shorter HTTPRoute or transport timeout does not increment this counter.
