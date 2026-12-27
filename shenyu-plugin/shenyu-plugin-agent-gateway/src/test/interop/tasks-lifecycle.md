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
# Remote MCP Tasks lifecycle proposal

This executable proposal targets a remote report tool that survives the HTTP
request that submitted it. Only the fixture enables task methods. The gateway
runtime continues to serve its existing synchronous tools.

## Deployment example and compatibility

An example deployment would enable the following **proposed** binding; these
keys are illustrative and cannot be pasted into an existing ShenYu rule.

```json
{"tool":"reports.report","protocolProfile":"native-2026-07-28","extension":"io.modelcontextprotocol/tasks","stateOwner":"remote"}
```

| Entry and remote | Ownership and routing | Proposed behavior |
| --- | --- | --- |
| Authenticated MCP 2026-07-28, Tasks negotiated, named tool supports Tasks | Two gateways use the same remote endpoint and the caller's distinct upstream principal | Submit with tools/call, inspect status and terminal outcome with tasks/get, cancel with tasks/cancel |
| Shared service credential across tenants/subjects | Remote cannot distinguish owners | Disable this binding until trusted shared ownership and reauthorization exist |
| Remote unavailable or lost state after a restart | Only the remote owns execution and results | Report unavailable or unknown; never resubmit automatically |
| Legacy, local, synchronous-only, or absent extension | Existing synchronous contract | No Tasks capability advertised; never translate a task receipt into a completed result |

The protocol basis is [MCP Tasks, revision 2026-07-28](https://tasks.extensions.modelcontextprotocol.io/specification/2026-07-28/tasks).
The proof pins mcp 2.3.0, FastMCP 4.2.6 and fastmcp-tasks 4.2.6. Both HTTP legs
use Streamable HTTP at the same revision. The proposed binding requires
`server/discover` to advertise `io.modelcontextprotocol/tasks: {}` under
`capabilities.extensions`, and `tools/list` to include the configured tool.
Each task request declares the same extension under
`params._meta["io.modelcontextprotocol/clientCapabilities"].extensions`.
The fixture requires background execution for `report`; it rejects a missing
opt-in with `-32021` before execution. Only the server decides whether a tool
returns a task. A general client must also handle an inline completed call.
The current native adapter from #8196 declares empty client capabilities and
accepts only inline results. Enabling its profile alone does not enable Tasks.

The creation result carries `resultType: "task"` and a flat `taskId`.
The terminal get carries the outcome. The proof does not implement
listing, input_required continuation, update, notifications, callbacks or
another result-retrieval method.

## Ownership, routing and operations

Recheck the current trusted tenant, subject, tool grant, binding and tool
availability on every operation. The gateway must never select a remote URL
from a client-supplied task ID or forward a caller's bearer token unchanged.
For this single-tool proof the relay maps each authenticated caller to a separate
test credential. The SDK scopes task IDs by tenant (`client_id`) and subject
(`sub`). The test denies both the same subject in another tenant and a different
subject in the same tenant, even when they know a valid ID. The SDK verifies
that the HTTP routing header agrees with the JSON-RPC method.
A multi-remote deployment needs an
authenticated route handle or shared ownership directory, current authorization,
and a rule for configuration changes. Never reroute an outstanding handle to a
replacement backend with a different identity.

The remote owns working, completed, failed and cancelled states, immutable
terminal outcomes and retention. Only submission acceptance returns a receipt.
The relay generates a logical invocation ID for each submission. JSON-RPC IDs
identify individual exchanges and may repeat across clients. A bounded test
trace (128 records) correlates successful authorized exchanges by owner and
remote task ID to that original invocation. It is neither a routing index nor
durable audit storage. An access-controlled production audit should distinguish
submit accepted, outcome unknown, complete, fail, cancel requested, cancel
observed and expired. Never record tool arguments, result text or credentials.
The pinned SDK represents an ordinary tool exception as a completed task with
`result.isError=true`. A client must inspect both fields before reporting
business success. A separate controlled protocol fault produces the failed state with
a correlated JSON-RPC error and no business result. Client disconnect alone leaves an accepted task running. Cancelling a task
requests that its owner stop execution; actual termination depends on the tool.
A lost submit response leaves the client without a handle and with an unknown
outcome. Neither gateway may retry it. Operator investigation or a verified
remote idempotency mechanism is needed to recover that outcome.

## Controlled limits

The report service has three fixed fixture principals, one active report per
principal, eight submission attempts and sixteen external polls per principal
per rolling second. Admission checks the previous task at the remote, including
when a caller has lost its receipt. A terminal or expired predecessor frees the
slot on the next submission. HTTP request occupancy ends with the individual
exchange. Slow or disconnected pollers do not own execution capacity. Each
report has an eight-second execution deadline, admits at most 64 UTF-8 bytes
of report text, and keeps its terminal result for five seconds. The input body
limit at the test gateway is 32 KiB. The five-second result TTL is separate
from SDK bookkeeping. In fastmcp-tasks 4.2.6, `creation.py` adds a 900-second
buffer to the execution TTL for routing keys, arguments and context snapshots.
`handlers.py` refreshes that 905-second window on successful lookups. The
experiment verifies expiry of result access and does not claim immediate
erasure of metadata. Authenticated principals and rate-window keys
are fixed in this experiment. The proposal requires independent limits for
shared worker queues, storage and serialized response bytes in production.
Hard backend outages must fail capacity checks closed.

## Verification and production boundary

Run with a Java 17 runtime from the repository root:

```sh
uv venv --python 3.12 /tmp/shenyu-mcp-tasks-venv
uv pip install --python /tmp/shenyu-mcp-tasks-venv/bin/python 'mcp==2.3.0' 'fastmcp[tasks]==4.2.6' 'fastmcp-tasks==4.2.6'
SHENYU_TASKS_PYTHON=/tmp/shenyu-mcp-tasks-venv/bin/python ./mvnw -pl :shenyu-plugin-agent-gateway -am test -Dtest=McpTasksOwnerProofTest -Dsurefire.failIfNoSpecifiedTests=false
```

The test starts two independent ShenYuWebHandler chains in one JVM and a
separate Python SDK server. It closes the submitting gateway after the receipt,
starts a fresh instance with only credential bindings, then checks that a new
client can also continue on the peer gateway. It exercises ownership denial,
grant revocation, tool removal, bounded polling, completion against cancellation,
oversized output, a discarded submission response, a later deliberate submission,
expiry and reacquisition of capacity. A controlled clock exercises the rolling
rate window; retention uses the real remote clock. The test relay is specific
to this proof. The remote memory backend has no survival guarantee across
remote restart or process loss.

Before a runtime feature, integrate verified capability negotiation and explicit
per-tool selection into the catalog. Use the existing trusted security, admission
and audit boundaries, enforce result filters at retrieval, and validate shared
capacity and routing against a durable remote deployment. Production acceptance
also requires a policy for grant withdrawal with already-running work and for
backend credential replacement. The proof gives revoked users no further result
access; simply withdrawing their access does not terminate work on their behalf.
