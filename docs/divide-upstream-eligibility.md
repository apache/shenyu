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

# Inspect Divide upstream eligibility on one gateway

Enable the existing gateway diagnostic bundle with `shenyu.diagnostics.enabled=true`.
The ZIP contains `sections/divide-upstream-eligibility.json`. Its JSON array samples
the last 16 selectors to receive nonempty Divide discovery updates, in update
order, and the first 16 endpoints from each submission. Read the corresponding
section status in `manifest.json` before interpreting the rows.

| Fields | Source and interpretation |
| --- | --- |
| `discovery.ready`, `discovery.draining`, `discovery.appliedAtEpochMs` | The latest locally applied Divide discovery update. A later removal clears the sample. This timestamp describes configuration application. |
| `poolMembership` | At collection time, `IN_POOL` and `OUT_OF_POOL` describe membership in this gateway's healthy snapshot before route-specific filtering. `NO_PUBLISHED_POOL` means there was no snapshot. `UNKNOWN` can mean the 64-element inspection limit prevented a conclusion. The last probe time and cause of exclusion are unavailable here. |
| `breaker.phase`, `breaker.remainingWaitMillis` | `ORDINARY_ALLOWED`, `WAITING`, `PROBE_ELIGIBLE` or `PROBE_IN_FLIGHT` describe the selector/address circuit breaker. The remaining wait applies to `WAITING`. One real request must acquire a recovery probe. Diagnostic collection does not acquire one. |
| `selectorRef`, `endpointRef` | Process-keyed opaque references. Identical endpoint addresses in different selectors have separate references. Restarting the gateway changes the references. |

A ready member can be in the local pool while its breaker is waiting. A draining
member can leave the healthy pool while its breaker permits ordinary traffic.
Neither state by itself establishes how a canary, sticky or explicit-target rule
will route a particular request.

The bundle observes separate owners at collection time. A missing or conflicting
namespace yields unknown evidence without identifying fields. The gateway
retains bounded ambiguity history to avoid attributing an older selector's
breaker to a different namespace. A truncated section signals incomplete
coverage, including skipped unsafe identities, configured sample or scan
limits, and the existing bundle byte/time budgets. Once selector coverage is lost
through eviction or failed application, later exports conservatively continue
to signal partial coverage. A build without the Divide evidence source reports
`UNSUPPORTED`. The archive's total budget can further truncate or skip sections,
as recorded in the manifest.
