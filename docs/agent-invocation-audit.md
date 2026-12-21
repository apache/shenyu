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

# Agent invocation audit

Agent Gateway and AI Proxy can emit metadata-only invocation audit events when `shenyu.plugins.agent.audit.enabled=true`.

## Record contract

Logical and attempt events have schema version `2`, a logical request id, selector/rule ids, configuration version, policy version, target, decision, bounded outcome/reason, optional HTTP status, and timestamp. Logical records are terminal results; attempt records are separately numbered and correlated by the same request id.

For a registry-rendered AI request, the logical record and each actual upstream attempt carry the effective `promptId` and `promptVersion`. A cache hit emits the logical record with the same captured revision. Other requests omit these fields.

Schema version `2` adds the usage enrichment fields to the version-1 terminal records, and the optional `retryCount` of a logical record. Schema version `3` adds non-terminal `GOVERNANCE` observations. Their outcome is a policy result (`ALLOW`, `WOULD_DENY`, `DENY`), not execution success or failure. They share the request id for correlation but must not be counted as logical calls, attempts, or billable usage. Existing version-1 terminal records and their single owner remain unchanged. Consumers that do not support version 3 must skip these records rather than treating every non-attempt as a terminal result.

An AI logical record may carry an optional `retryCount`: the number of retries that were registered as attempts for that request. It excludes primary and fallback attempts, as well as retries blocked or cancelled before registration. Once an attempt is registered, the count is observed even if no request reaches the upstream. When an attempt was registered and no retry started, the count is zero.

### Reading an absent `retryCount`

`retryCount` applies only to AI logical records. Attempt records, governance observations and MCP logical records never carry it.

The field was added without changing schema version `2`. In an AI logical record, its absence can mean the producer predates the field or the request ended before registering any attempt. Consumers should treat absence as unknown. Only an explicit `retryCount=0` means that an attempt was registered and no retries started. The default log sink omits an absent count and prints an explicit zero as `retryCount=0`.

An attempt record may carry the timing boundaries observed during that attempt: `headersMillis` for the upstream response headers and `firstByteMillis` for the first upstream body byte. Both are elapsed milliseconds from the start of that attempt, so they share an origin with the attempt duration and can be compared with it directly. The first byte is measured on the raw upstream bytes, before any protocol conversion. A logical record may carry `downstreamFlushMillis`: the elapsed milliseconds from the start of the logical request until the response bytes were handed to the downstream write path. This is the gateway-side handover, not the moment the client received the bytes, which the gateway cannot observe. A boundary that was not observed stays absent rather than being reported as a zero, and an attempt record never carries the handover because the handover belongs to the logical request.

Trusted tenant and subject are included when a server-side identity adapter resolves them. No prompt, arguments, response body, credential, raw API key, header map, or trace id is stored. W3C trace ids are correlation-only when used by tracing, never identity.

Target is optional metadata. The bridge omits caller-supplied targets that are blank, longer than 256 characters, padded with whitespace, or contain control characters. It preserves the logical rejection record and its trusted identity, outcome and status; it does not truncate an invalid target into another tool name. Valid targets remain unchanged, and direct audit-event builders retain strict metadata validation.

Policy version identifies the admission contract (`tool-grant-intersection-v1`, `agent-ai-admission-v1`, `key-auth-admission-v1` or `agent-rule-admission-v1`), not a revision of an external identity provider's policy. Configuration version is the captured node-local Agent Gateway rule generation. Standalone AI Proxy and rejected invalid configuration have no such generation and explicitly report `unknown`; no fingerprint of credential-bearing configuration is emitted.

## Request budget facts

A logical record and an attempt record may carry the request budget the execution ran under: `timeoutBudgetMs` for the effective request budget and `remainingBudgetMs` for what was left of it.

The effective budget belongs to the logical request. It is published once, where the layer that owns the deadline establishes it, and it is never reset when an attempt starts. A later publication cannot narrow a budget that an already running attempt was admitted against.

The remaining budget is observed at the admission decision that admitted the attempt. An attempt record therefore reports the budget it was actually admitted against, and a logical record reports the remaining budget of the most recent decision. The value belongs to the attempt the decision admits: it is consumed by that attempt and is never carried over to a later one, so an attempt that starts without a new decision reports no remaining budget instead of inheriting a consumed one. An attempt that failed or was cancelled after its admission still reports the budget it was admitted against, because the admission already happened.

A budget that was never observed stays absent rather than being reported as zero. A remaining budget of zero is a real fact that means the deadline had passed, and it is reported as such.

## Fallback transition facts

An attempt record that actually started a fallback carries the transition it began: the provider and the resolved model of the failed target, the provider and the resolved model of the fallback target, and a bounded reason (`UPSTREAM_STATUS`, `UPSTREAM_TRANSPORT` or `CREDENTIAL_FAILURE`). The failed attempt itself carries no transition facts, because its record is published before the fallback decision is made; the failed attempt and the fallback attempt are adjacent in the one-based attempt sequence and share the request id. A fallback that is suppressed, whose target cannot be prepared, or that never starts creates no attempt record and therefore no transition facts. Logical records and MCP records never carry transition facts.

The provider and the model are reported only when the gateway actually resolved them. An unresolved model stays absent instead of being replaced by a placeholder. The reason is bounded to the three values above so that consumers do not depend on upstream error text.

## Outcomes

Logical and attempt records use `SUCCESS`, `TOOL_ERROR`, `REJECTED`, `RATE_LIMITED`, `TIMEOUT`, `CANCELLED`, and `SERVER_ERROR`. MCP attempt presence is marked after pre-execution validation; its terminal snapshot and duration come from the logical owner, including validation, result filtering and response writing. It is an actual-execution marker, not an upstream wire-latency metric. Rejected authorization or missing client capabilities never create an attempt. Reasons are bounded strings such as `TOOL_REPORTED_ERROR`, `DEADLINE_EXCEEDED`, `DOWNSTREAM_CANCELLED`, `HTTP_500`, `CREDENTIAL_REJECTED` and `INVALID_CONFIGURATION`.

The bridge consumes existing `AiRequestObservation` and `AgentMcpTerminalObservation` events. It does not create another request registry or complete an inherited logical call again. AI retry and fallback attempts use the existing one-based attempt sequence. Application terminal observers continue receiving events even when audit delivery fails. Key Auth rejection happens before Agent Gateway and produces a separate admission terminal record with a fresh server request id and no invented tenant/subject/model; it does not create an AI call or upstream attempt. Existing response status/body remain unchanged, including Key Auth's existing response-status convention. HTTP status is an assigned status, not proof of response delivery.

## Delivery

The shared `shenyu-spring-boot-starter-agent-audit` is included by both Agent Gateway and AI Proxy starters; AI-only deployment does not require Agent Gateway. The default observer submits metadata to ShenYu's existing `AbstractLogCollector`, which delivers asynchronously to SLF4J logger `org.apache.shenyu.agent.invocation.audit`. Callback exceptions cannot alter a gateway response. Applications may replace the observer bean with an external nonblocking sink, or provide an `AgentInvocationAuditConsumer` for worker-side batch delivery.

The adapter reuses the existing collector's single-client bounded admission, worker, batches of up to 100, polling interval of approximately 100 ms and `LoggingQueueMetrics`. Queue saturation rejects new records; accepted/dropped/backlog/capacity have the existing collector-class labels. Sink exceptions increment `AgentInvocationAuditCollector.getFailedRecords()` and emit a fixed warning without exception payloads. The collector interrupts its worker and attempts a final queue flush on close; it does not guarantee delivery of an interrupted in-flight batch, persist records, retry failed batches or count post-close submissions as queue overflow. Final flush runs on the shutdown caller and depends on the sink's timeout behavior. Custom sinks must bound their blocking time. This is best-effort, not lossless delivery.

Configuration:

| Property | Default | Meaning |
|---|---:|---|
|`shenyu.plugins.agent.audit.enabled`|`false`|Enable the managed observer.|
|`shenyu.plugins.agent.audit.queue-capacity`|`8192`|Maximum waiting records.|

Retention and remote delivery are owned by the configured logging or storage backend, not by the gateway plugins.

## Known identity boundary

AI traffic inside Agent Gateway uses the inherited immutable trusted tenant/subject context, including a rejection before AI Proxy. Standalone AI Proxy requests do not infer tenant/subject from an API key or trace id and remain unscoped. MCP uses its resolved security identity. AI Proxy includes the synchronized mapping's internal database ID when available; older Admin payloads without an ID remain supported and leave that field absent. Key Auth's current authentication contract has no separate credential-record ID, so it is left absent rather than substituting a raw key. Neither the presented proxy key nor the upstream credential is copied into audit events.

## Integration baseline

The request/terminal contracts from PR #7860 are now on master. This candidate still integrates runtime governance from PR #7921; the audit delta must be reviewed against the resulting master after that prerequisite merges. The earlier independent prototype's identity interface, completion logic and custom queue are not used.
