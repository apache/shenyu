# Agent Gateway Plugin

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

## Overview

The Agent Gateway plugin adds a request-scoped context to selected LLM traffic
and then continues the existing plugin chain. Explicitly matched MCP rules use
a bounded tools entry instead, with optional local and remote resource support.
It does not replace the AI Proxy or legacy MCP server. Remote aggregation reuses
the repository-managed MCP SDK `mcp-core` wire models and uses a request-owned
JDK HTTP adapter for outbound calls. Only the MCP entry reads its body.

Agent Gateway 插件为匹配的 LLM 请求建立请求级上下文并继续现有链；显式匹配的 MCP 规则使用有界入口，可单独启用远程 tools 聚合以及本地/远程 resources。它不替换 AI Proxy 或旧 MCP Server；聚合复用仓库统一管理的 MCP SDK `mcp-core` 协议模型，出站调用使用请求独享的 JDK HTTP 适配。仅 MCP 入口读取自己的正文。

## AI request id correlation

The optional `aiRequestId` plugin (default sort 168) establishes one logical AI
request id before Agent Gateway. A matched LLM rule reuses that id instead of
generating a second one; MCP rules keep their own entry id in the first delivery.
When the AI RequestId plugin is absent or does not match, Agent Gateway continues
to generate a fresh LLM id as before.

Response headers remain compatible:

- `X-Shenyu-Agent-Request-Id` is still controlled only by `responseRequestId`.
- The AI RequestId plugin writes the canonical `X-Shenyu-Ai-Request-Id`.
- When both are returned they carry the same value; Agent Gateway does not write
  the canonical header itself.

See [AI RequestId](../../docs/ai-request-id.md) for activation, ordering,
CORS exposure, logging and upgrade details.

## Enablement

Add the starter dependency:

```xml
<dependency>
    <groupId>org.apache.shenyu</groupId>
    <artifactId>shenyu-spring-boot-starter-plugin-agent-gateway</artifactId>
</dependency>
```

Enable local bean assembly explicitly:

```yaml
shenyu:
  plugins:
    agent:
      gateway:
        enabled: true
```

The Admin plugin is initialized disabled. Enable `agentGateway` in Admin only
after the starter is loaded. Disabling the Admin plugin stops new context
creation while leaving the existing AI Proxy and MCP plugins unchanged.

## Optional authenticated JWT identity bridge

The Agent Gateway starter can adapt an existing Spring Security Resource Server
authentication. It does **not** authenticate raw JWTs, create a decoder/filter chain,
or turn the legacy JWT plugin's forwarded headers into trusted identity.
The application must include its Resource Server dependencies and configure its
reactive security chain to verify signatures, permitted algorithms, issuer,
audience and token lifetime before requests reach Agent Gateway.
Reuse the application's authentication; do not register a second authentication
service merely for MCP.

This bridge is disabled by default. Application configuration, not Admin rule
JSON or client metadata, selects its authority:

```yaml
shenyu:
  plugins:
    agent:
      gateway:
        enabled: true
        security:
          jwt:
            enabled: true
            issuer: https://idp.example.com/issuer
            audience: shenyu-agent-mcp
            # Choose exactly one tenant policy:
            tenant-claim-required: true
            # Or configure a tenant used only when tenant_id is absent:
            # tenant-claim-required: false
            # default-tenant: explicitly-assigned-tenant
```

Only an authenticated `JwtAuthenticationToken` installed on the exchange principal
is accepted. The bridge additionally requires the exact configured `iss` and
an `aud` string or collection containing the configured audience; its principal name must
equal the nonblank `sub` claim. It reads these dedicated, verified claims:

| Claim | Contract |
| --- | --- |
| `tenant_id` | Nonblank tenant string. Only an absent claim can use explicit `default-tenant`; null/invalid values are rejected. Startup requires exactly one of `tenant-claim-required: true` or `default-tenant`, so missing-tenant behavior is an explicit deployment policy. |
| `tool_grants` | Optional array of exact tool names; absence grants nothing. Generic OAuth scopes/roles are not implicitly MCP permissions. |
| `tool_denies` | Optional array of exact tool names; deny takes precedence over grant. |
| `resource_grants` | Optional array of exact resource definition names, including `server.name` for remote resources; intersected with `allowedResources`. |

For example, signed claims `"tool_grants":["orders.lookup","inventory.lookup"]`
and `"tool_denies":["inventory.lookup"]` grant only `orders.lookup`, still
intersected with the rule's `allowedTools`. Listing and execution share that
same effective set. Denied tools are not disclosed by the list and cannot be
called directly. Remote names retain their `server.tool` prefix.

Claims are copied into an immutable identity. Identity strings are bounded at
256 characters; each permission collection at 1,024 entries; tool names at 128
ASCII letters, digits, underscores, dots or hyphens. Wildcards and malformed
collections are rejected, not partially accepted. Invalid or absent identities
produce the existing generic HTTP 401 before consuming the MCP body; transport
preflight checks still precede identity resolution. Missing permission produces
the existing authorization result, not an anonymous identity.

Exactly one `AgentMcpSecurityResolver` may be registered. Enabling this bridge
together with another resolver is a startup error, even with `@Primary`;
disable the bridge when installing a different explicit authority. Optional
JWT APIs are not required when it is disabled; enabling without them fails
startup. Legacy custom adapters remain compatible: their two-argument
`AgentMcpIdentity` has no tenant, not an implicit default. Tenant-aware governance
must handle that absence explicitly. This change does not infer OAuth login or
API-key identity from arbitrary principals.

The tenant is available to a provider through the request-local Reactor
`AgentMcpExecutionContext.getTenant()`; no identity header is added to remote
MCP calls. The bridge neither logs credentials/claims nor owns SDK/key lifecycles.
For scope mappings, opaque tokens or OAuth2 login, use the separate
[principal adapter](../../docs/agent-gateway-principal-authorization.md)
and disable `security.jwt`.

### Explicit resource grants in built-in adapters

Resource permissions are separate from tools. All built-in adapters default to
an empty resource grant set; neither `tool_grants`, generic scopes/roles, request
headers, arguments nor `_meta` grant resources. The effective set is the exact
intersection of the verified identity's resource grants and rule
`allowedResources`, shared by `resources/list`, `resources/templates/list` and
`resources/read`. Grants name definitions, not URIs or URI-template expansions.
For example, `local_status` names a local provider and `orders.status` names the
upstream `status` resource exposed by configured server `orders`.

Use only one security adapter. The JWT bridge above accepts the following
**verified** JWT claims (the Resource Server still owns token verification):

```json
{
  "iss": "https://issuer.example",
  "aud": ["mcp"],
  "sub": "service",
  "tenant_id": "tenant-a",
  "tool_grants": ["orders.lookup"],
  "tool_denies": [],
  "resource_grants": ["local_status", "local_record", "orders.status"]
}
```

Key Auth uses an explicit deployment-owned binding to the authenticated rule,
not the API key or caller-supplied identity headers:

```yaml
shenyu:
  plugins:
    agent:
      gateway:
        enabled: true
        security:
          key-auth:
            enabled: true
            bindings:
              - namespace-id: production
                selector-id: service-selector
                rule-id: service-rule
                tenant: tenant-a
                subject: service
                tool-grants: [orders.lookup]
                tool-denials: []
                resource-grants: [local_status, local_record, orders.status]
```

The Principal adapter supports the same `resource_grants` array from trusted
JWT, introspection or OAuth2-login attributes, subject to its configured source
and authority checks. Optionally map an exact verified scope explicitly:

```yaml
shenyu:
  plugins:
    agent:
      gateway:
        enabled: true
        security:
          principal:
            enabled: true
            source: jwt
            issuer: https://issuer.example
            audience: mcp
            scope-mappings:
              - scope: inventory:read
                tool-grants: [orders.lookup]
                resource-grants: [local_status, local_record, orders.status]
```

For this Principal example the authenticated claims include `sub: service`,
`tenant_id: tenant-a`, the configured issuer/audience and `scope: inventory:read`.
For `opaque-token`, configure the same issuer/audience checks and obtain these
attributes from the trusted introspector. For `oauth2-login`, select that source
and configure `registration-id` instead of issuer/audience; only attributes from
that authenticated registration are used. An explicit `default-tenant` may fill
an absent tenant claim, never a malformed one. Unmapped scopes grant nothing.

Each example also requires registered providers/catalog entries and a separate
Agent Gateway rule, for example:

```json
{
  "trafficType": "mcp",
  "mcp": {
    "allowedTools": ["orders.lookup"],
    "allowedResources": ["local_status", "local_record", "orders.status"],
    "responseMode": "json"
  }
}
```

`local_record` may name a template such as `record://items/{id}`; authorization
uses `local_record`, not `record://items/42`. Remote permission names keep their
`server.name` prefix; use the catalog's canonical `mcp-resource://` URI for reads.
Resource grant arrays are limited to 1,024 entries and names to 256 characters,
using the resource definition name validation (including namespaced names), with
no controls, surrounding whitespace, blank names or wildcard `*`. Malformed
explicit claims reject the identity as a whole; malformed bindings/scope mappings
fail startup. Collections are copied into immutable snapshots so later policy
bean mutation, concurrent identities and subscription reuse cannot mutate grants.
Tool denial precedence, legacy identity constructors and custom resolvers are
unchanged. Resource access still requires the independent rule intersection.

## Rule handle

The LLM rule handle uses these fields:

```json
{
  "trafficType": "LLM",
  "responseRequestId": true
}
```

The existing MCP plugin remains independently configurable. `trafficType` is
required and must be exactly `LLM` or `mcp`. `responseRequestId` is an
optional boolean and defaults to `false`. Admin rejects unknown fields,
malformed JSON, missing required fields, invalid field types, and unsupported
traffic types before saving or importing an `agentGateway` rule handle. At
runtime, unknown fields in existing configurations are logged and ignored for
forward compatibility. Malformed JSON, missing required fields, invalid field
types, and unsupported traffic types return HTTP 500 because they are server-side
configuration errors. A selector with `continued=false` has no
rule handle, so this plugin passes it through without creating a context.

When enabled, the response contains the gateway-generated
`X-Shenyu-Agent-Request-Id` header. A client-provided value with the same name
is never used as the internal request ID.

## Context contract

### MCP tools entry and Accept policy

An MCP rule uses `"trafficType": "mcp"` and an `mcp` configuration, for example:

```json
{
  "trafficType": "mcp",
  "mcp": {
    "allowedTools": ["order_status"],
    "responseMode": "json"
  }
}
```

The tools entry supports `server/discover`, `tools/list` and `tools/call`. Local tools
must be explicitly registered; remote tools come from the separately enabled
managed catalog. Rule permissions intersect trusted server-side tool grants
for both paths. Missing trusted identity is rejected. See
[Remote tools aggregation](#remote-tools-aggregation) for configuration and
the outbound contract. Resource methods are described separately below and use
independent resource grants.

The entry targets the [2026-07-28 Streamable HTTP client contract](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/streamable-http#sending-messages):
clients must explicitly list both `application/json` and `text/event-stream` in
`Accept`, with positive quality values. `responseMode` selects the server's
successful response format; it does not change the client's two-format contract.
This entry intentionally returns HTTP 406 for JSON-only, SSE-only, missing,
wildcard-only, or zero-quality required types, in either response mode. The
protocol's client requirement does not itself mandate this server rejection
status; 406 and explicit-type enforcement are this entry's strict policy, not a
claim that every server must reject those clients. Malformed Accept is HTTP 400.
Rejection precedes body subscription, identity resolution and tool invocation;
preflight errors use ordinary JSON in either mode. JSON-only compatibility is
not enabled by choosing `responseMode=json`.

| Accept | responseMode=json | responseMode=sse |
| --- | --- | --- |
| `application/json, text/event-stream` | JSON result | SSE result |
| `application/json` or `text/event-stream` alone | 406 | 406 |
| Missing, wildcard-only, or required type with `q=0` | 406 | 406 |
| Malformed media type | 400 | 400 |

### Protocol support and compatibility

This is an implementation contract for the bounded entry, not a claim of
complete MCP conformance or final protocol approval. Protocol-version and
compatibility decisions remain open to community discussion. The
[fixed versioning contract](https://modelcontextprotocol.io/specification/2026-07-28/basic/versioning)
uses per-request version metadata rather than an initialization handshake.

| Boundary | Current entry behavior |
| --- | --- |
| Inbound version | Only `2026-07-28`; older inbound requests are not implicitly accepted or upgraded |
| `server/discover` | Advertises that version, tools, and resources when resources are configured |
| `tools/list` | Complete permission-filtered local and enabled remote list; any supplied inbound cursor is rejected |
| `tools/call` | One authorized local Provider or remote tool invocation per subscription, without retry |
| `resources/list`, `resources/templates/list` | Complete permission-filtered local/remote lists; inbound cursors are rejected |
| `resources/read` | One authorized registered resource; its URI is an identifier, never a caller-selected destination |
| Successful response | JSON or one final SSE frame by default; explicitly selected native tools can stream numeric progress before the final frame |
| Inbound lifecycle | No `initialize`, protocol session, GET listener or session DELETE endpoint; outbound sessions are managed separately |
| `prompts/list`, `prompts/get` | See [authorized prompts](../../docs/agent-gateway-prompts.md) |
| Other methods | Rejected; no MRTR, Tasks or subscriptions |

These behaviors apply only after an enabled, continued MCP rule matches. The
plugin does not expose a universal `/mcp` path. Unmatched or disabled traffic,
LLM rules and independently routed legacy MCP traffic keep their existing chain.
An initialization-based client must use a separately configured legacy endpoint
or an explicit client adapter. Upgrading the SDK alone does not provide
interoperability with the newer wire contract. Each remote binding selects
its own outbound profile as described under [Remote tools aggregation](#remote-tools-aggregation).
This selection does not relax inbound checks or allow arbitrary protocol
version negotiation.

The parser accepts one UTF-8 JSON-RPC 2.0 object with a string or integral ID,
object `params`, and object `_meta`. It requires a string
`io.modelcontextprotocol/protocolVersion` and object
`io.modelcontextprotocol/clientCapabilities`. Batch, notification, response and
request/response-hybrid bodies are rejected. Client metadata is not trusted
identity or a replacement for server-side grants.

| Header | Validated against |
| --- | --- |
| `MCP-Protocol-Version` | `_meta.io.modelcontextprotocol/protocolVersion` |
| `Mcp-Method` | JSON-RPC `method` |
| `Mcp-Name`, for `tools/call` | `params.name`; canonical Base64 sentinel decoding is supported |

Each mirrored header must have one safe value. Header names are case-insensitive,
but values must match exactly. `Content-Type` must be UTF-8 `application/json`.
Absent Origin is not authentication; a supplied Origin must exactly match the
rule's allowed origins, and duplicate origins are rejected. A client-supplied
session ID does not select identity or request state.

### Results, errors and authorization

Visible and callable tools share the intersection of registered tools, rule
`allowedTools` and trusted identity grants. An empty intersection grants no
calls. With a valid rule/registry configuration, unknown and invisible names
have the same public denial. A rule referring to an unregistered tool instead
fails as server misconfiguration, not a successful empty list. Record-level
authorization belongs to the Provider; tool-name permission alone is not enough.

The local Provider returns a business JSON object. The entry encodes it as
`structuredContent` plus one text item and `isError=false`. Declared argument
validation failures and explicit `AgentToolExecutionException` failures instead
produce a sanitized `isError=true` result. Unexpected exceptions and empty
Provider completion are internal protocol errors. Providers must not return an
entire remote `CallToolResult` expecting lossless passthrough. Enabled remote
tools use the dedicated catalog path in this plugin instead: native result
fields are preserved without the local business-object wrapper, and the entry
sets `resultType=complete` for its inbound response contract.

Successful discovery/list results use `resultType=complete`, `ttlMs=0` and
`cacheScope=private`; calls also have `resultType=complete`. Discovery/list results
include server information in `_meta`; this does not create a shared identity
cache. Remote call results retain their upstream `_meta`.

The following matrix assumes an authenticated request passing preceding checks;
it does not specify precedence when several inputs are invalid.

| Condition | HTTP | Body |
| --- | --- | --- |
| Invalid Origin / non-POST / unsupported media / rejected Accept | 403 / 405 / 415 / 406 | Ordinary JSON transport error; malformed media headers use 400 |
| Missing trusted identity | 401 | Ordinary JSON transport error |
| Invalid JSON or UTF-8 | 400 | JSON-RPC error `-32700`, null ID |
| Invalid envelope, including batch or notification | 400 | JSON-RPC error `-32600`, null ID |
| Invalid metadata or parameters; supplied list cursor | 400 | JSON-RPC error `-32602` |
| Missing, duplicate or mismatched mirrored header | 400 | JSON-RPC error `-32020` |
| Unsupported version / method | 400 / 404 | JSON-RPC error `-32022` with supported versions / `-32601` |
| Unknown or forbidden tool | 403 | JSON-RPC error `-32602` |
| Missing required client capability | 400 | JSON-RPC error `-32021` with the missing capability tree |
| Declared Provider argument or business failure | 200 | JSON-RPC result with `isError=true` |
| Invalid server configuration / unexpected tool failure / encoded response overflow | 500 | Configuration or sanitized internal error; no tool retry |
| Enabled remote catalog has no complete current generation | 503 | JSON-RPC error `-32023`, `Remote catalog unavailable`; local-only calls are also refused |
| Request body overflow / execution deadline | 413 / 504 | Ordinary JSON transport error |

Transport and JSON-RPC error responses are JSON in either response mode,
including failures occurring after body parsing. Business failures are results
with `isError=true` and still follow `responseMode`. Parsed protocol errors
preserve the available RPC ID; preflight errors
do not parse the body to recover one. Once the response is committed, the handler
propagates a failure rather than writing a second response. A disconnected client
is not guaranteed to receive an error body.

### Deadlines, isolation and configuration limits

One execution budget covers identity resolution, body acquisition, parsing,
local Provider or remote tool execution, encoding and response writing. The
invocation receives its absolute deadline. The handler cancels the current reactive subscription on
timeout or downstream cancellation, without closing shared registry/pool state.
Termination cleanup is request-local; equal client RPC IDs or supplied session
IDs do not merge calls. Adapters must honor cancellation for their own transport;
this entry cannot kill blocking code, roll back a side effect or stop billing.

After execution has terminated, an uncommitted error write has a separate
best-effort budget of at most `min(1000, timeoutMs)` milliseconds. It does not
extend the Provider's execution allowance. Earlier server filters/connection
policies have their own budgets.

| MCP rule field | Default | Bounds / behavior |
| --- | --- | --- |
| `allowedTools` / `allowedOrigins` | Empty sets | Explicit unique names / exact HTTP(S) origins; no wildcard grant |
| `responseMode` | `json` | `json` or `sse`; does not relax Accept validation |
| `progressTools` | Empty set | Explicit subset of `allowedTools`. Requires SSE, a native remote tool and an authorized caller with a progress token. |
| `timeoutMs` | 30000 | Integer 100–120000 |
| `maxRequestBytes` | 262144 | Integer 1024–1048576, UTF-8 bytes |
| `maxResponseBytes` | 1048576 | Integer 1024–4194304, includes SSE framing |

Admin rule create/update/import rejects unknown fields and invalid known values.
Runtime rule parsing permits unknown fields but rejects invalid known values. Rules
are captured per subscription; later updates affect new requests, not the
in-flight snapshot. `configurationVersion` is a node-local generation, not an
Admin revision. Local tool registration is frozen at startup; enabled remote
tools use the managed catalog's directory updates, credential-version bindings
and outbound session lifecycle described below. Server codec limits may be
smaller than rule limits and remain effective.

### Contract regression coverage

`AgentMcpRequestParserTest` covers envelope, version and mirrored-header checks;
`AgentMcpDispatcherTest` covers discovery, permission filtering, result/error
semantics and asynchronous isolation. `AgentMcpHttpHandlerTest` covers both
response modes, strict Accept, HTTP error mapping, byte limits and cancellation
through body, execution and writing. Config/registry/plugin/Starter tests cover
assembly and snapshot boundaries. Aggregation, remote client, transport policy,
credential resolver and catalog lifecycle tests cover the optional remote path.
Passing these targeted tests is not complete
MCP, OAuth, full-project or arbitrary-client acceptance, nor a reviewer approval.

### Request context

`AgentTrafficContext` is immutable and is created per subscription. It contains
only the generated request ID, traffic type, selector ID, and rule ID. During
downstream execution it is available from the dedicated Reactor context key
`AgentGatewayConstants.REACTOR_CONTEXT_KEY` and the exchange attribute
`AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE`.

The context is not stored in a global map or thread-local. It does not contain
the request body, credentials, response content, or mutable plugin-chain state.
Each subscription gets its own context. The same exchange should not be
subscribed concurrently, because exchange attributes are shared by that request.

## Tool call metrics

When the existing ShenYu Metrics plugin runs before Agent Gateway, it installs
a server-side terminal callback. No new exporter, endpoint, dependency or Admin
configuration is required. Without that plugin, calls behave as before and no
MCP statistics are recorded.

`shenyu_agent_mcp_calls_total{outcome}` counts one logical call per subscription,
starting only after authentication and valid `tools/call` parsing. It includes
subsequent authorization/argument rejection, not just provider invocations.
Discovery, listing, malformed input and pre-authentication refusals remain in
the existing HTTP metrics; they are not tool calls. Retries and upstream attempts
are not introduced or counted separately.

The six fixed outcomes are `success`, `tool_error` (including invalid tool
arguments reported as MCP `isError=true`), `rejected`, `server_error`, `timeout`
and `cancelled`. A result computed by a tool is not a successful call until its
response write completes. Encoding/write failures count as `server_error`;
deadline expiry and downstream cancellation are distinct. Each subscription
records at most one terminal event, even with repeated RPC ids or late signals.

`shenyu_agent_mcp_call_latency_millis{outcome}` uses monotonic elapsed time from
validated parsing through the terminal response write/error/cancellation. Its
`_sum` and `_count` can be used for mean latency in milliseconds. This first
version reuses the existing histogram registration/buckets; it does not claim
a new percentile policy. No subject, tool name, RPC/request id, configuration
version, arguments or response body is a metric label.

For a time window, the logical-call failure ratio is
`(tool_error + server_error + timeout) / (success + tool_error + server_error + timeout)`.
Use rates/increases of the terminal counter, not cumulative process totals;
report authorization refusals and cancellations separately. An empty denominator
means no applicable observations, not a zero failure rate. Callback failures are
best-effort observation failures and do not change a response or trigger retries.

No token or cost metric is emitted: MCP does not supply a trusted model-usage
source here, and missing usage must not be represented as zero or estimated from
tool-call count/result length. Remote-catalog-specific labels, per-tool metrics,
in-flight gauges and persistent reporting remain outside this first version.

## Scope

The entry supports local/remote tools and explicitly configured resources.
Callback bridging and usage/cost accounting are not included.
Tool result filtering is described separately below. Legacy MCP sessions and AI Proxy stay separate.

For the remote-owned long-running task experiment and its measured limits, see the [MCP Tasks lifecycle proposal](src/test/interop/tasks-lifecycle.md).

## Remote tools aggregation

All remote tools use `server.tool` names; lookup preserves original tool names
including dots. A complete directory generation is leased across each operation.
Authorization is the same rule/security intersection as local providers. Remote
native results keep content, structuredContent, isError, opaque `_meta` and
extension fields, without the ordinary local-provider business wrapper.

Enable the managed catalog separately from the plugin:

```properties
shenyu.plugins.agent.gateway.enabled=true
shenyu.plugins.agent.gateway.aggregation.enabled=true
shenyu.plugins.agent.gateway.aggregation.allowed-endpoints=https://192.0.2.10:443/mcp
shenyu.plugins.agent.gateway.aggregation.credentials-directory=/run/shenyu/mcp-credentials
```

The exact allowlist is deployment-controlled, not changed by an Agent or Admin
configuration. The first version supports literal IPv4 HTTPS with normal JDK
CA/hostname verification; certificates must include the target IP SAN. DNS names,
proxies, redirects, link-local/metadata addresses and remote plaintext HTTP are
rejected. Local `http://127.0.0.1:<port>/<path>` remains available. IPv6 is not supported.
The documentation IP above is an example, not a verified remote deployment.

Save this secret-free **plugin** configuration in Admin, not a rule handle:

```json
{"aggregation":{"revision":"orders-v1","servers":[{"name":"orders","endpoint":"https://192.0.2.10:443/mcp","credentialRef":"service/orders","credentialVersion":"v1"}]}}
```

Each server accepts an optional string `protocolProfile`. Omitting the field
selects `legacy-2025-06-18`. To use a stateless upstream, add
`"protocolProfile":"native-2026-07-28"` beside `credentialVersion`.
Explicit null, blank, unknown and non-string values are rejected. Both profiles
use the same endpoint allowlist and mounted credential file format.

| Outbound profile | Catalog refresh | Tool invocation | Remote resources |
| --- | --- | --- | --- |
| `legacy-2025-06-18` | `initialize`, `notifications/initialized`, then paginated `tools/list` when advertised | Uses the negotiated session ID when supplied. A session is closed with DELETE. | Available when enabled and advertised |
| `native-2026-07-28` | `server/discover` must advertise `2026-07-28` in `supportedVersions` and include the tools capability before `tools/list` | Each `tools/call` POST carries the version, empty client capabilities, and mirrored method and tool name. Only `resultType="complete"` is supported. | Skipped, including when legacy targets in the same catalog expose resources |

Native requests can move between gateway instances. Each gateway discovers its
own directory. Each POST describes the entire protocol request and uses the
target's fixed service credential. There is no initialization handshake, session
header, GET recovery stream or DELETE. An unsupported result (including
`input_required` or a missing discriminator), a protocol error, or a disconnect
ends the call. ShenYu never replays a dispatched tool call or switches profiles
on failure. A tool requiring custom `Mcp-Param-*` headers or input schema
constraints that the catalog cannot represent causes the refresh to fail.
Optional display metadata can be omitted when mapping a tool definition into
the catalog. The invocation path retains the upstream's complete raw tool result.
The [versioned interoperability evidence](src/test/interop/interop-evidence-v1.json)
records the SDK revisions, transport modes and observed calls. To reproduce it
from the repository root with Java 17, Node.js and npm, run:

```sh
npm --prefix shenyu-plugin/shenyu-plugin-agent-gateway/src/test/interop ci --ignore-scripts --no-audit --no-fund
SHENYU_MCP_SDK_INTEROP=true ./mvnw -pl shenyu-plugin/shenyu-plugin-agent-gateway -am test \
  -Dtest=McpSdkInteropTest -Dsurefire.failIfNoSpecifiedTests=false
```

This opt-in Maven command runs two tests. One invokes
`node --test src/test/interop/progress.test.mjs` to verify progress ordering
with the published SDK alone. The other routes SDK calls through two independent
gateways. The Surefire report for `McpSdkInteropTest` should show two executed
tests and zero skips.
Inspect `progress.events` in the module's `target/mcp-interop-8196.json` for
monotonic timestamps. Both SDK callbacks must precede the upstream return
and the final client result. A separate call checks upstream termination on
disconnect. The previously recorded #8196 baseline predates this extension.

Each Server may also carry the optional trusted payload budgets described in
[Remote payload budgets](#remote-payload-budgets). Omitting both keeps the legacy
8 KiB transport limit, so existing configurations are unchanged.

Admin validates unknown/duplicate/missing fields, bounds and endpoint syntax
before saving or importing; the gateway uses the same parser. Existing data-sync
channels feed an owned, bounded configuration worker. No custom production HTTP
configuration endpoint, gateway DB access or Agent-provided target is introduced.

The starter creates one `ManagedRemoteMcpCatalog` per gateway application context,
fed by the existing data-sync channel for that gateway's configured namespace
(`shenyu.namespace`). That catalog owns its control-update fence, worker, directory
generations and client leases. Every discovery/list/call pins one complete generation,
then checks local/remote name collisions and rule/identity grants in that view.
Different gateway contexts do not share catalog state. This is not an in-process
multi-namespace router: deployments must keep the sync namespace boundary intact.
Deployment allowlists and credential resolution remain operator-controlled;
Admin cannot widen that transport boundary.

An empty server array explicitly removes remotes; rules must also stop naming
removed tools, otherwise the existing unknown-tool configuration check fails closed.

Compatibility: this plugin previously had no plugin-config field contract.
Blank configuration and `{}` remain valid for local-only use. Any other stored
top-level fields must be removed or migrated before the next save/import,
including a save made only to toggle another plugin property: only `aggregation`
is accepted now. This does not change other plugins' configuration contracts.

Mount `service/orders/v1.json` below the credential directory, readable only by
the gateway operator/service account and not writable by gateway/API clients:

```json
{"name":"orders","endpoint":"https://192.0.2.10:443/mcp","credentialRef":"service/orders","credentialVersion":"v1","bearerToken":"<service-token>"}
```

The resolver reads a bounded versioned file and verifies its independent name,
full endpoint, reference and version binding. Paths must remain inside the real
mounted directory; token contents and secret-store errors are not logged.
Deployments may replace the resolver with one trusted `RemoteServiceCredentialResolver`
bean. This is a mounted-file integration, not a managed Vault/KMS client or an
automatic file watcher. OS permissions and read-only secret mounts remain deployment duties.
Agent Authorization, Cookie and request metadata are not forwarded.
The trusted Agent subject also stays inside the gateway; no subject-identity
header is sent to the remote server. Outbound authentication uses only the
target-bound fixed service credential. Debug response diagnostics contain only
server, method, generated outbound id, status and byte count, never credentials,
Agent identity or result bodies.

Validate configuration before replacing the directory. Invalid configuration
leaves the previous directory available until its original freshness deadline.
A valid replacement withdraws the old directory before resolving credentials.
Missing credentials or failed discovery leave remote access unavailable until
a successful recovery or explicit update.
Old in-flight calls retain their captured version;
removing a credential file alone does not revoke already captured leases.
Disable/removal withdraws new remote access immediately, including an in-progress
candidate. Queue overflow also withdraws access and requires an explicit valid refresh.
An endpoint cleanup failure is isolated to that client instance: it cannot be reused,
but it does not permanently block an unrelated replacement generation. Shutdown still
reports the failed cleanup and does not claim false success. Closed catalogs,
overlapping refresh reservations and exhausted generation budgets reject reservation
with the same sanitized catalog-unavailable exception. Superseded updates allocate no
generation or client.
Failure diagnostics belong to the latest control-event revision; a newer event
clears the superseded failure even when the older event exits without publication.
An empty failure field does not mean ready: check the current generation too.
Typed `diagnosticsState()` snapshots are available to Java callers; `diagnostics()`
retains the secret-free map export for existing management consumers.
The active generation's `capabilities` list names each server, the gateway entry
and ingress version, its outbound profile and version, supported methods and
result types, JSON/SSE response modes, resource support, and translation limits.
Retired generations keep their clients for admitted calls. The capability list
describes the generation available to new requests.

Fail-closed scope: while the enabled catalog has no complete current generation,
every MCP operation using that catalog is refused, including discovery and purely
local tools. The entry returns HTTP 503 / JSON-RPC `-32023` rather than a generic
gateway-bug error. There is no implicit last-good-generation or local-only fallback.
An explicit empty remote configuration can restore a complete local-only view.

By default both outbound profiles accept JSON or a single final SSE response. They bound tool
pagination and calls and reject delegation of nonempty request `_meta`. Only the
legacy profile supports opt-in resource pagination and reads, and prompt pagination and retrieval.
The limits are 8 servers, 4 pages per server, 16 remote tools, 8 KiB per request
or response by default (per-server configurable within the documented bounds),
64 in-flight requests per client and a 5-second directory update.
Legacy sessions have a 5-minute idle threshold and a 2-second DELETE timeout.
The trusted request deadline bounds the individual HTTP future; cancellation does not promise
remote business rollback, termination of arbitrary backend code or stopped billing.

For `native-2026-07-28` calls, a rule such as
`{"allowedTools":["reports.run"],"responseMode":"sse","progressTools":["reports.run"]}`
allows a client to send `params._meta.progressToken`. Each update carries only
the caller's token, numeric progress and optional total. The same authorization,
admission, deadline and terminal audit apply to the whole call. Updates do not
create extra attempts or expose upstream message text. The filtered final result
is sent once. Without a token, the existing single-response behavior applies.
A progress call requires HTTP 200 and `text/event-stream` from the upstream.
A different status or content type (including JSON) returns HTTP 502 with
JSON-RPC `-32028`, “Upstream did not return a progress stream”. The tool may
already have run, so the gateway never retries the call.

The queue holds eight updates per call, plus one item requested by the merge
stage. If a slow reader fills the queue, the next update aborts the call and
cancels the upstream exchange. The gateway does not combine or drop updates
to keep the call running. After streaming starts, a failure closes the stream
without a second response.

Upgrade gateways before enabling the field in Admin. See the [MCP tool progress contract](../../issue-spec/specs/mcp-tool-progress/spec.md).

### Remote payload budgets

Every remote Server accepts two optional integer fields, `remoteRequestBytes` and
`remoteResponseBytes`. They are trusted **plugin** configuration: they are parsed
and validated by the same shared parser in Admin and gateway, captured in the
immutable `RemoteServerBinding.Config` snapshot when a directory generation is
created, and never read from a rule handle, Agent request, request `_meta` or
result metadata.

| Field | Default | Minimum | Hard maximum |
|---|---|---|---|
| `remoteRequestBytes` | `8192` | `1024` | `65536` |
| `remoteResponseBytes` | `8192` | `1024` | `1048576` |

```json
{"aggregation":{"revision":"orders-v2","servers":[{"name":"orders","endpoint":"https://192.0.2.10:443/mcp","credentialRef":"service/orders","credentialVersion":"v1","remoteRequestBytes":16384,"remoteResponseBytes":32768}]}}
```

Both outbound profiles count serialized UTF-8 request bodies before sending.
Response limits count raw body bytes, including the envelope and SSE framing,
for discovery, handshake, pagination and calls. For a native progress call the
configured `remoteResponseBytes` bounds the whole raw stream, that is every
`notifications/progress` update plus the terminal result, SSE framing
included. The effective cap is therefore the smaller of `remoteResponseBytes`
and the independent 64 KiB stream limit. The 8 KiB per normalized frame,
64 KiB total and 128-event limits still apply inside that budget, so a legacy
configuration that omits `remoteResponseBytes` keeps 8192 bytes for a native
progress stream until it raises the field. Entry `maxRequestBytes` and
`maxResponseBytes` remain independent limits.

Rejection happens at the earliest layer that can decide:

- Admin/import rejects out-of-range, non-integer, duplicate or unknown fields
  before persistence, through the shared configuration contract;
- the gateway rejects the same configuration while validating a data-sync update
  and keeps the previous generation;
- the remote client refuses requests above `remoteRequestBytes` before dispatch;
- both transports reject oversized `Content-Length` or any non-identity
  `Content-Encoding` before reading the body. They never inflate compressed
  data. Chunked and SSE responses are cancelled when observed bytes exceed
  the limit, without retrying the call.

These are per-exchange limits, not a heap reservation. At 8 servers and 64
in-flight calls per client, the sum of response budgets is 4 MiB by default
or 512 MiB at the maximum, before admission limits. Allow for request data,
buffer copies, decoded objects and draining generations when sizing the heap.

### Managed refresh timing and recovery

The aggregation object accepts optional `refreshConcurrency` (default 1, range
1-8) and `refreshPolicy`. An omitted policy uses the defaults below. An explicit
policy must contain all four integer fields; null, strings, decimals, integer
overflow, unknown fields and duplicate fields are rejected by the shared parser.

```json
{
  "aggregation": {
    "revision": "orders-v1",
    "servers": [],
    "refreshConcurrency": 2,
    "refreshPolicy": {
      "refreshIntervalMs": 60000,
      "initialBackoffMs": 1000,
      "maxBackoffMs": 30000,
      "maxRetries": 3
    }
  }
}
```

The empty server list in this example does not poll; configure the trusted
server references shown above to enable remote discovery. The normal interval
is bounded to 5 seconds-1 hour. Backoff must satisfy
`1 second <= initialBackoff <= maxBackoff <= refreshInterval`; the fast-retry
budget is 0-8 retries after the initial attempt. No value is silently clamped.

One delayed task is scheduled after an attempt finishes. It submits a signal
to the existing bounded serial control queue; credential resolution remains on
the owned blocking-capable worker. Successful discovery resets the failure streak
and schedules the normal interval. Default temporary-failure waits are 1, 2 and
4 seconds, followed by one recovery probe per 60-second interval until success.
Credential-resolution and rejected-definition failures use the normal interval
without fast retries. Invalid configuration stops polling until corrected;
queue overflow requires an explicit valid update. Endpoint cleanup follows the quarantine budget described below.
Every attempt resolves credentials again. No discovery retry replays `tools/call`.
Before resolving credentials, a periodic attempt withdraws the previous directory
and closes idle retired clients. A slow credential source therefore cannot keep
the previous directory available while the refresh waits.

The normal refresh interval is also the hard admission age of a published remote
snapshot (60 seconds by default). At or beyond that age, new operations fail closed
even if the timer or control worker has been delayed. The age check and snapshot
lease acquisition share the publication monitor. Existing leases may finish;
retired clients close after their final lease ends. There is no age grace period.
Publication and its monotonic timestamp are committed together, before asynchronous
cleanup finishes. The internal publication callback is nonblocking and identifies
one complete generation; it is not a public contract version or an approval hook.

Polling uses each server's configured outbound protocol profile. It does not
subscribe to change notifications. Discovery observes added, changed and
removed tool definitions and publishes a complete directory. Each refresh still
uses the fail-closed lifecycle, including a temporary unavailable period during
discovery. Old-snapshot retention and automatic local-only fallback are disabled.
Configuration replacement, disable and close cancel the pending timer and fence
late results under the same monitor used for final publication. A polling attempt
keeps its configuration revision while allocating a new directory generation;
neither value is a stable public tool-contract version or a contract pin.

### Catalog diagnostics and Prometheus metrics

`diagnosticsState().refresh()` contains immutable, secret-free numeric state.
`lastSuccessAgeMillis` uses a monotonic clock and grows without another refresh.
It is -1 until the current configuration first publishes; it continues growing
after an outage and resets on recovery. Configuration replacement, disable and
close discard the prior configuration's timestamp. Availability is separate from
age: a remembered successful publication does not authorize stale-directory use.

With the existing Prometheus metrics service enabled, the process exposes:

| Metric | Meaning |
| --- | --- |
| `shenyu_agent_mcp_catalog_refresh_total` | Remote discovery attempts started |
| `shenyu_agent_mcp_catalog_failures_total` | Failed current attempts; invalid configuration and superseded outcomes excluded |
| `shenyu_agent_mcp_catalog_recoveries_total` | Successful discovery following failures in the same configuration |
| `shenyu_agent_mcp_catalog_configured` | Active catalogs configured with remote targets |
| `shenyu_agent_mcp_catalog_available` | Active catalogs publishing remote directories |
| `shenyu_agent_mcp_catalog_failure_active` | Active catalogs with a current validation or discovery failure |
| `shenyu_agent_mcp_catalog_consecutive_failures` | Largest bounded failure streak |
| `shenyu_agent_mcp_catalog_last_success_age_seconds` | Largest live last-success age; -1 if no current configuration has published |

These fixed series have no target, tool, revision, endpoint, principal or credential
labels. Sources can register before or after the metrics service starts and are
removed on catalog close; at most 16 active sources are retained. Normally the
starter creates one source per gateway context. Multiple active sources are summed
for state counts and use the maximum for age/streak gauges. Discovery counters
are process-wide: closing a catalog removes its live state but retains its
counts. A failed snapshot supplier reports unavailable with an active failure
without interrupting other sources or resetting the counters.

For alerts, distinguish `failure_active > 0` from the expected temporary
`configured > available` state during discovery. Treat age -1 as unknown, not fresh.
Choose an operational alert delay allowing for discovery and cleanup, separately
from the hard snapshot admission age above. Metric age does not authorize stale
access. A custom credential resolver must itself bound blocking work: polling
does not forcibly terminate arbitrary resolver code. Failure/recovery logs contain
only categories and fixed messages, with no exception messages or credentials.

### Official TypeScript client acceptance

The opt-in `RemotePromptNetworkTest#officialSdkListsAndGetsLocalAndRemotePrompts`
runs the unmodified `@modelcontextprotocol/client` **2.4.0** against real gateway
and upstream HTTP sockets. It pins the inbound `2026-07-28` protocol through the
SDK's public `versionNegotiation` option; it does not replace initialization with
a handwritten request transport. Both gateway response modes and upstream
JSON/SSE results are exercised. The client verifies local and namespaced remote
list/get, pagination, required arguments, denied authentication and permission
revocation. The fixture also checks fixed outbound credentials, no forwarded
client cookie/identity and no remote get after revocation.

Install this test-only client in a directory **outside the repository**, using
Node.js 20 or newer:

```shell
npm install --prefix /absolute/path/mcp-client --save-exact --ignore-scripts @modelcontextprotocol/client@2.4.0
./mvnw -pl shenyu-plugin/shenyu-plugin-agent-gateway -am test \
  -Dtest=RemotePromptNetworkTest \
  -Dsurefire.failIfNoSpecifiedTests=false \
  -Dshenyu.test.mcp.client.root=/absolute/path/mcp-client
```

Set `shenyu.test.node` when the Node executable is not on PATH. The SDK cases
are opt-in when `shenyu.test.mcp.client.root` is absent; Java HTTP regressions
continue to run normally. Per-client method/status summaries are written under
the module's `target/official-prompts-*.json`; they contain fixture data only.
This demonstrates the pinned SDK client path, not arbitrary-client compatibility.

#### Connecting with `@modelcontextprotocol/client`

The Agent Gateway MCP entry accepts only the `2026-07-28` request-scoped
contract and does not accept legacy `initialize` handshakes. Tested with
`@modelcontextprotocol/client@2.4.0` on Node.js `v24.21.0`:

| `Client` option | First request observed | Result against `2026-07-28` entry |
| --- | --- | --- |
| Omitted (default) | `POST initialize` (`protocolVersion: "2025-11-25"`, no `_meta.io.modelcontextprotocol/protocolVersion`, no `MCP-Protocol-Version` or `Mcp-Method` header) | Rejected (HTTP 400 / JSON-RPC `-32602`, `Missing or invalid request metadata`) |
| `{ versionNegotiation: { mode: 'auto' } }` | `POST server/discover` (`MCP-Protocol-Version: 2026-07-28`) | Succeeds through `server/discover`, `tools/list`, `tools/call` |
| `{ versionNegotiation: { mode: { pin: '2026-07-28' } } }` | `POST server/discover` (`MCP-Protocol-Version: 2026-07-28`) | Succeeds through `server/discover`, `tools/list`, `tools/call` |

Minimal example (pinning `2026-07-28` explicitly is recommended when you know
the route targets this entry; replace `{ pin: '2026-07-28' }` with `'auto'` if
you want negotiation on compatible servers):

```typescript
import { Client, StreamableHTTPClientTransport } from '@modelcontextprotocol/client';

const url = new URL('http://127.0.0.1:9195/mcp');
const transport = new StreamableHTTPClientTransport(url);
const client = new Client(
  { name: 'example-client', version: '1.0.0' },
  { versionNegotiation: { mode: { pin: '2026-07-28' } } },
);

try {
  await client.connect(transport);
  const { tools } = await client.listTools();
  const result = await client.callTool({ name: 'echo', arguments: { msg: 'hi' } });
  console.log({ tools: tools.map(tool => tool.name), result });
} finally {
  await client.close();
}
```

- Both `auto` and `pin: '2026-07-28'` sent `Accept: application/json, text/event-stream`,
  `Content-Type: application/json`, `MCP-Protocol-Version: 2026-07-28`, `Mcp-Method`,
  and (for `tools/call`) `Mcp-Name`, and succeeded against both JSON and SSE
  responses.
- **Version negotiation vs. response format:** `versionNegotiation` selects the
  MCP wire contract (`server/discover` vs. `initialize`). The gateway rule's
  `responseMode` (`"json"` or `"sse"`) controls only the successful response
  encoding; clients must still advertise both `application/json` and
  `text/event-stream` in `Accept` regardless of `responseMode`.
- **Legacy clients:** Initialization-based clients (such as 1.x SDK releases or
  2.x clients left in default mode) should connect to the legacy MCP Server
  URL/path configured in ShenYu (for example `/mcp` or another route served by
  `shenyu-plugin-mcp-server`) rather than this `2026-07-28` Agent Gateway entry.
- Verified with `@modelcontextprotocol/client@2.4.0` on Node.js `v24.21.0`
  against a local HTTP stub matching `AgentMcpRequestParser`'s rejection for
  missing request metadata and the `2026-07-28` JSON/SSE response contract;
  other SDK versions (such as `2.5.0` or `1.32.2`) and a full gateway process
  were not re-run in this check.

### Legacy outbound session recovery

The request-owned adapter remembers the optional `MCP-Session-Id` returned by the older
remote contract. If a request carrying that ID receives HTTP 404, only that client's
current session binding is invalidated; a stateless target receiving 404 remains an
ordinary upstream error and is never assigned an invented session ID. The failed
logical `tools/call` is not replayed. Agent Gateway returns HTTP 502 / JSON-RPC
`-32026` with an unknown-outcome error, because the remote side effect may already
have happened. The next eligible operation performs a fresh initialize/initialized
handshake; concurrent expiry observations issue their own requests only once and
coalesce on cleanup/reinitialization work.

A transient handshake transport failure, timeout, HTTP 408/425/429 or 5xx fails
the current operation but is not cached for later operations. Concurrent later
operations share one recovery attempt. If initialize already allocated a session,
only its initialized notification is retried; a new session is not allocated.
Protocol-invalid responses and other HTTP rejections remain cached until the
client is replaced. Failed business requests are never replayed by recovery.

An idle session is reclaimed before its next use after five minutes. Its bounded
DELETE is shared by concurrent operations with at most two attempts per abandoned
binding during normal traffic. Exhausting one binding's budget does not disable
idle expiry for its replacement. The client keeps only the most recently exhausted
binding for shutdown. Earlier exhausted sessions depend on remote expiry.
The per-client `exhaustedCleanupCount()` diagnostic is available only to direct
callers holding a `RequestScopedMcpClient` instance. Catalog-level diagnostics
expose whole-client cleanup failures. Shutdown attempts each distinct active,
pending and retained binding. Concurrent shutdown subscribers share
an attempt, and a failed shutdown can be retried. HTTP 404 during cleanup is accepted
because the remote session may already be gone. No request context or Agent identity
is attached to recovery requests.

The caller's remaining deadline bounds readiness, including cleanup and recovery.
Before any recovery handshake, the adapter checks its catalog generation guard;
withdrawn configurations cannot create a session with captured credentials. Safe
directory/read failures use the catalog-unavailable response rather than claiming
an unknown mutating tool outcome.

Failed endpoint cleanup is retried once, then retained in an identity-based quarantine
visible in client diagnostics. New allocation stops at the quarantine budget;
shutdown retries retained endpoints and reports only unresolved cleanup failures.
Historical failure diagnostics remain bounded and do not permanently poison a later
successful shutdown. This is outbound recovery only; it does not add a cap or idle TTL
to the legacy SDK servlet's inbound session store.

The MCP SDK `0.18.3` Streamable HTTP servlet transport looks up sessions in a
local map and returns HTTP 404 for an unknown `MCP-Session-Id` on a session-bound
POST. This behavior belongs to the SDK servlet. The legacy ShenYu WebFlux
transport has its own session lifecycle. Deployments are currently
expected to route one outbound target to one compatible remote instance (or a backend
that owns replicated session state). Sticky multi-replica routing, remote-server TTL
and maximum-session behavior are deployment properties and must be documented by the
operator; the gateway does not assume affinity or a session store.

### Legacy inbound session acceptance boundary

The ShenYu WebFlux Streamable HTTP and SSE providers support separate per-replica
session limits and idle expiry under `shenyu.plugins.mcp.server.session` (#8469).
Both limits default to disabled. A positive `max-sessions` requires a positive
`idle-timeout`. See the [MCP Server configuration](../shenyu-plugin-mcp-server/README.md)
for sweep timing, capacity and admission behavior. Pending SSE output bounds and
slow-consumer termination are separate from healthy-session idle expiry.
These settings do not apply to the SDK servlet or provide distributed session
routing. Use a single replica or arrange session affinity externally.

## Resource aggregation

Register local `AgentResourceProvider` Spring beans with immutable
`AgentResourceDefinition` metadata and a lazy `read` implementation. This remains
an application extension, not dynamic Java loading. Remote resources reuse the
existing allowlisted endpoints, fixed service credentials, request-owned HTTP
adapter and complete directory generations. They require the additional
deployment opt-in `shenyu.plugins.agent.gateway.aggregation.resources-enabled=true`.
Its default is false; existing tools-only deployments do not issue resource
discovery requests. Only legacy targets advertising resources are queried.
A legacy resource-only target does not receive `tools/list`.

An Admin MCP rule can specify:

## Configured HTTP tools

The matched MCP rule can expose existing gateway HTTP routes without one Java
Provider per tool. Plans use the MCP Server plugin's `requestTemplate` /
`argsPosition` vocabulary, but not its session holder or blocking callback.

```json
{
  "trafficType": "mcp",
  "mcp": {
    "allowedResources": ["local_status", "orders.status"],
    "allowedTools": ["order_http"],
    "httpTools": {
      "order_http": {
        "description": "Look up an order through the existing HTTP route",
        "inputSchema": {
          "type": "object",
          "properties": {"orderId": {"type": "string"}},
          "required": ["orderId"]
        },
        "requestConfig": {
          "requestTemplate": {"method": "GET", "url": "/orders/status"},
          "argsPosition": {"orderId": "query"}
        }
      }
    },
    "responseMode": "json"
  }
}
```

The trusted security adapter must independently supply resource grants using
`new AgentMcpIdentity(subject, toolGrants, resourceGrants)`. Existing two-argument
adapters grant no resources. Effective permissions are the intersection of these
grants and `allowedResources`, for both listing and reading. Tool grants cannot
authorize resources. Admin rejects unknown or malformed fields before persistence.

Remote permission names are `server.resourceName`. URI identifiers are reversibly
namespaced as `mcp-resource://server/<percent-encoded-original-uri>`; simple template
variables remain expandable. For example `test://status` on `orders` is exposed
as `mcp-resource://orders/test%3A%2F%2Fstatus`. Reads select exactly one authorized
registration, decode the original identifier once, and use that fixed server's
`resources/read` callback. No generic HTTP/file URI fetching is provided. Returned
content identifiers must match the original requested resource and are rewritten
to the exposed identifier; conflicting or malformed results are refused. Local
providers cannot occupy the reserved `mcp-resource:` namespace.

Repeated variables must have identical values. Reads fail before calling a
provider if the variable boundaries are ambiguous. For example, expanding
`library://books/{category}/{title}` with a title containing `%2F` can produce
the same namespaced URI as a different category and title. Use a single
variable for values that can contain the encoded separator. A single variable
still preserves `%2F` without decoding it into a path separator.

The initial contract supports exact resources and simple named URI-template
variables, not all RFC6570 operators, subscriptions, list-change notifications or
completion. Names and identifiers must be unambiguous. Remote discovery consumes
at most four pages per list and sixteen combined resource/template definitions;
local registration is limited to sixteen definitions and a read to sixteen
content items. Existing transport byte/deadline limits still apply. The inbound
list is complete and unpaginated; supplying a cursor is an error, not silently
ignored. When resource discovery is enabled, resources and tools share the managed
refresh policy above and publish as one complete directory generation. Changed or
removed resources are discovered by the same bounded polling and recovery cycle.

Resource results support text or canonical-base64 binary content. Unknown and
unauthorized identifiers use the same sanitized HTTP403 / JSON-RPC `-32002`
response. A malformed/unavailable remote catalog keeps the existing overall
fail-closed policy. In-flight reads hold their directory generation across a
configuration update, and cancellation releases only the current request/lease.
The existing logical tools/call metrics and span are not relabeled as resource
observations; unified resource observability is a separate governance item.

Protocol references: [resources](https://modelcontextprotocol.io/specification/2025-06-18/server/resources)
and [inbound mirrored metadata](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/streamable-http).

Operators must separately configure the ordinary gateway route and its upstream.
The fixed URL is a relative gateway path, not an upstream address or client
template: only letters, digits, underscores, hyphens and single slashes are
supported initially. No query, fragment, percent escapes, dot segments, absolute
URLs or path substitutions are accepted. Upstream network controls remain the
responsibility of existing routing plugins and deployment policy.

The bounded first contract supports GET/query and POST/query or flat JSON-body
mapping. Each scalar property must have an exact query/body mapping, with string,
boolean, number or integer types; no implicit coercion, nested body paths, header
templates or arbitrary JSON Schema assertions. At most 16 tools and 16 properties
per tool; names/parameters at most 64 characters, descriptions 2048, paths 512,
argument representations 2048. Unknown fields and unallowed names fail validation
in Admin and the gateway. Plans are immutable and follow the existing rule sync;
new requests see updates without restarting, while in-flight calls keep their plan.

Authorization and namespace collision checks precede HTTP execution. Each
subscription forks the existing web-handler plugin snapshot with a new cursor,
fresh attributes, a newly constructed HTTP body and a bounded private response.
Internal markers skip both MCP entries, not the other gateway plugins. Parent
headers/cookies/principal/web session are not delegated. Business authentication
must be provided by the configured HTTP route; this does not bypass downstream
security plugins or provide per-record business authorization.

Successful JSON responses become `structuredContent: {httpStatus, body}` and the
matching JSON text copy, then pass through the merged field-filter/metrics path.
No upstream response headers or cookies reach the MCP client. Non-2xx, session
cookies, missing route completion or unsupported content are refused without tool
retry; body size and request construction share the configured byte budgets.
The captured HTTP deadline propagates cancellation; its classified failure is
HTTP 504 / JSON-RPC -32025 before the outer handler deadline. The outer handler's
existing deadline response remains unchanged. No rollback of remote side effects
or guarantees about detached backend work are made.

The default remains no HTTP plans. Startup Java Providers and remote MCP tools
remain available with exact-name collision rejection. Custom plugin chains must
explicitly implement `fork()`; unsupported chains fail closed for HTTP invocation
without changing ordinary traffic. Dynamic Java/JAR loading, OTel, Token accounting,
field mapping, prompts/resources and model fallback are outside this feature.

### Delegating an identity to a protected HTTP route

A grant for `orders.lookup` lets a caller execute the tool. The orders API owns
the decision to release each record. In this example it accepts an assertion
issued by the gateway and checks **both** the authenticated tenant and subject
against the owner of the requested order. The client supplies only the order ID.

**Set up the two trust stores.** In a fresh local directory, generate an Ed25519
key and a versioned gateway credential file. The backend receives only
`orders-public.pem`. Mount `credentials/` read-only for the gateway and restrict
write access to the operator. Use a protected transport to the backend in a
deployment. The loopback HTTP example below runs all services on one host.

```sh
umask 077
python3 -m venv .venv
. .venv/bin/activate
python -m pip install 'PyJWT[crypto]>=2.10,<3'
python - <<'PY'
import base64, json
from pathlib import Path
from cryptography.hazmat.primitives import serialization as s
from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

key = Ed25519PrivateKey.generate()
directory = Path("credentials/orders")
directory.mkdir(parents=True)
(directory / "v1.json").write_text(json.dumps({
    "issuer": "shenyu-orders", "credentialRef": "orders", "credentialVersion": "v1",
    "tool": "orders.lookup", "method": "GET", "path": "/api/orders/lookup",
    "audience": "orders-api", "allowedScopes": ["orders.read"],
    "privateKeyPkcs8Base64": base64.b64encode(key.private_bytes(
        s.Encoding.DER, s.PrivateFormat.PKCS8, s.NoEncryption())).decode("ascii")
}))
Path("orders-public.pem").write_bytes(key.public_key().public_bytes(
    s.Encoding.PEM, s.PublicFormat.SubjectPublicKeyInfo))
PY
export ORDERS_CREDENTIALS_DIR="$PWD/credentials"
```

**Start the protected backend.** Save this as `orders.py` alongside the public
key and run `python orders.py` in the virtual environment. It pins the algorithm,
key ID, public key, issuer and audience, checks the signed route, scope and
validity window, then authorizes the individual record.

```python
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qs, urlsplit
import jwt

public_key = Path("orders-public.pem").read_bytes()
owners = {"A": ("tenant-a", "alice"), "B": ("tenant-b", "bob")}
route = "/api/orders/lookup"

class Orders(BaseHTTPRequestHandler):
    def do_GET(self):
        url = urlsplit(self.path)
        if url.path != route:
            return self.send_error(404)
        try:
            headers = self.headers.get_all("Authorization", [])
            if len(headers) != 1 or not headers[0].startswith("Bearer "):
                raise ValueError()
            token = headers[0][7:]
            if jwt.get_unverified_header(token).get("kid") != "orders:v1":
                raise ValueError()
            claims = jwt.decode(token, public_key, algorithms=["EdDSA"],
                                issuer="shenyu-orders", audience="orders-api",
                                options={"require": ["iat", "nbf", "exp", "jti", "sub", "tenant",
                                                     "aud", "iss", "scope", "tool", "route"]})
            if (claims["route"] != "GET " + route or claims["tool"] != "orders.lookup"
                    or "orders.read" not in claims["scope"].split()):
                raise ValueError()
        except (jwt.PyJWTError, ValueError, AttributeError, TypeError):
            return self.send_error(401)
        ids = parse_qs(url.query).get("id", [])
        if len(ids) != 1 or owners.get(ids[0]) != (claims["tenant"], claims["sub"]):
            return self.send_error(403)
        body = json.dumps({"orderId": ids[0]}).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

if __name__ == "__main__":
    ThreadingHTTPServer(("127.0.0.1", 8181), Orders).serve_forever()
```

**Configure the gateway.** Install the Agent Gateway, key-auth, Divide, URI,
HTTP client and response plugins. In Admin, match `/agent` with a key-auth rule
whose handle uses `keyName: X-Api-Key` and a locally chosen secret `key`. Bind
that rule's actual namespace, selector and rule IDs in the gateway application.
Point a Divide selector for `/api/orders/lookup` at the single HTTP upstream
`127.0.0.1:8181` and enable a matching Divide rule. Keep the full path through
URI construction. Configure the ordinary route's security plugins as required.

```yaml
shenyu:
  plugins:
    agent:
      gateway:
        enabled: true
        delegation:
          http:
            enabled: true
            credentials-directory: ${ORDERS_CREDENTIALS_DIR}
        security:
          key-auth:
            enabled: true
            bindings:
              - namespace-id: ${KEYAUTH_NAMESPACE_ID}
                selector-id: ${KEYAUTH_SELECTOR_ID}
                rule-id: ${KEYAUTH_RULE_ID}
                tenant: tenant-a
                subject: alice
                tool-grants: [orders.lookup]
```

Apply this handle to the Agent Gateway rule for `/agent` and enable
`continued` on its selector.

```json
{
  "trafficType": "mcp",
  "mcp": {
    "allowedTools": ["orders.lookup"],
    "responseMode": "json",
    "httpTools": {
      "orders.lookup": {
        "description": "Look up one order",
        "inputSchema": {
          "type": "object", "properties": {"id": {"type": "string"}}, "required": ["id"]
        },
        "requestConfig": {
          "requestTemplate": {"method": "GET", "url": "/api/orders/lookup"},
          "argsPosition": {"id": "query"}
        },
        "identityDelegation": {
          "audience": "orders-api", "scopes": ["orders.read"], "ttlSeconds": 30,
          "credentialRef": "orders", "credentialVersion": "v1", "requireTenant": true
        }
      }
    }
  }
}
```

Set `ORDERS_API_KEY` to the inbound key configured in Admin and call the tool.
Order `A` returns `structuredContent.body.orderId`. Changing the argument to
`B` produces a tool error for the same authenticated caller.

```sh
curl -sS http://127.0.0.1:9195/agent \
  -H "X-Api-Key: $ORDERS_API_KEY" -H 'Content-Type: application/json' \
  -H 'Accept: application/json, text/event-stream' -H 'MCP-Protocol-Version: 2026-07-28' \
  -H 'Mcp-Method: tools/call' -H 'Mcp-Name: orders.lookup' \
  -d '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"orders.lookup",
    "arguments":{"id":"A"},"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28",
    "io.modelcontextprotocol/clientCapabilities":{}}}}'
```

**Policy and lifecycle.** Delegation is opt-in per HTTP tool. The built-in
file signer also requires the deployment flag and an existing credential
directory. An application can supply its own `AgentHttpIdentityDelegator`.
A configured tool without a signer fails closed. Regular tools continue to
receive isolated child requests. Only the child carries the new bearer
assertion, and downstream route authentication still runs.

| Rule field | Accepted values |
| --- | --- |
| `audience` | 1–256 ASCII letters, digits or `._:/-` |
| `scopes` | 1–16 unique strings of 1–64 ASCII letters, digits or `_.:/-` |
| `ttlSeconds` | Integer 1–300, default 30 |
| `credentialRef` / `credentialVersion` | 1–64 ASCII letters, digits, underscores or hyphens. The version also permits dots. |
| `requireTenant` | Boolean, default true. When false, an identity with no tenant produces an assertion with no tenant claim. |

The signer reads `<credentialRef>/<credentialVersion>.json` for each call.
The file pins the exact tool, method, route, audience and allowed scopes.
Additional claims are `jti` (fresh UUID) and `policy_version` (rule ID and
configuration generation, joined by a colon). Expiry is bounded by the tool
TTL, remaining call deadline and optional key `expiresAt` (ISO-8601 instant).
Use an atomic file replacement when rotating or setting `"revoked": true`.
Removal and revocation stop new issuance. An already delivered bearer remains
usable until expiry while its public key is trusted. Removing that public key
from backend trust prevents further acceptance. Install the new public key
before selecting its credential version in the tool rule.

Divide selects the upstream for the admitted route. The gateway binds that
selection for the invocation and checks the final request before HTTP dispatch.
Configure every selectable replica and canary for that route to serve the stated
audience. The operator owns that route-to-audience mapping. A synced policy
change or removal before dispatch rejects the pending delegated call.
An expired acquisition returns HTTP 504 / JSON-RPC `-32025`. Other delegation
failures return HTTP 424 / JSON-RPC `-32026` with a bounded `error.data.reason`
such as `TENANT_MISSING`, `KEY_UNAVAILABLE`,
`REVOKED_OR_EXPIRED` or `TARGET_MISMATCH`. The gateway does not retry the
delegated business request. Its built-in HTTP transports disable automatic
redirects and connection retries for the call. A custom transport must enforce
the same target and single-attempt contract. Cancellation cannot undo work a
backend has already performed. Default metrics and error diagnostics use bounded categories.
The separately enabled invocation audit sink follows its existing identity
retention policy. See [invocation audit](../../docs/agent-invocation-audit.md).

**Remote MCP.** The remote catalog continues to use its configured fixed
service credentials. Supporting delegated identity there requires an explicit
binding to the remote MCP server and tool, a compatible credential adapter
and a verifier at that target.

## Optional structuredContent field deletion

Configure explicit plans in the matched MCP rule, keyed by complete exposed tool
name. The default is absent/empty, preserving existing results without schema work.

```json
{
  "trafficType": "mcp",
  "mcp": {
    "allowedTools": ["crm.profile"],
    "structuredContentRemovals": {
      "crm.profile": ["/internalNote", "/customers/0/privateNote"]
    }
  }
}
```

Admin and gateway share the immutable validator. Only rule-allowed exact tool
names may have plans: no suffix/prefix matching or wildcard expansion. Paths are
relative to structuredContent, use `~0`/`~1` for literal tilde/slash, and end at
object fields. Root and array-element deletion are forbidden; array indexes may
reach object fields but do not shift elements. Missing optional fields are no-ops;
incompatible traversal fails. Limits: 32 tools, 32 paths/tool, 128 paths/rule,
512 characters/path, 16 path segments. Plans are captured with the request's
rule snapshot; an update does not change a call already executing.

Authorization precedes filtering preparation and provider execution. Results are
filtered after the tool completes and before JSON/SSE encoding and response-size
checks. Active filtering validates/copies at most 32 levels, 16,384 nodes and
2,097,152 aggregate Java character units. Failures do not retry the tool or return
the original/partially filtered result. The response is HTTP 502 / JSON-RPC
`-32024`, `Tool result filtering failed`, using JSON even for an SSE-configured rule.

Advertised remote outputSchema is kept unchanged in tools/list. When a plan is
active, compile that snapshot before invoking the target, then validate filtered
structuredContent against it. Active filtering requires a structuredContent object
for business errors too, and requires every result text block to be its complete
JSON copy. A server business error without a verifiable object is refused.
Local providers currently advertise no outputSchema; their results still use
the same configured deletion path.

Schema validation is intentionally bounded, not unrestricted JSON Schema support:
reference-free Draft 2020-12, absent or canonical `$schema`, up to 512 schema nodes,
16 levels and 65,536 aggregate characters; individual strings at most 4,096 and
arrays at most 128. Instance validation is limited to 2,048 nodes with the same
depth/string/character/array bounds. Composition nesting is at most two and each
allOf/anyOf/oneOf/prefixItems array at most four. References, regex pattern keywords,
unknown assertions/dialects and excessive complexity are explicitly refused;
standard Draft 2020-12 format remains an annotation, not an added assertion.
Only bundled standard meta-schema resources may load: no external HTTP, file or
arbitrary classpath resource fetching. This does not rewrite or weaken the schema.

Active plans use a strict result-copy contract, not best-effort text masking:

- structuredContent must be an object, and content must be an array of at most
  32 blocks (an empty array is permitted);
- every block must contain only type=text and a text string whose strict JSON
  object is equal to the original complete structuredContent. Duplicate keys,
  trailing documents, malformed/deep or excessive-token JSON are refused;
- each accepted text copy is rebuilt from filtered structuredContent, so removed
  fields cannot remain in those JSON copies. Free text, partial/different JSON,
  images/audio/resources, annotations and block metadata are refused;
- result metadata must be absent or an empty object. Unknown result extensions
  are refused. Optional isError must be boolean; optional resultType must be the
  fixed complete marker. Untrusted result rejection returns the same safe
  502/-32024 without tool retry or raw-result fallback;
- local calls under active plans omit generated serverInfo metadata. Known local
  validation/execution failures use fixed structured error messages and matching
  JSON text copies; provider exception details are not returned;
- disabled plans and tools without a configured plan keep existing behavior.

This protects declared object fields and their verified complete result copies.
**It is not automatic identification of every sensitive value**: values repeated
under other unconfigured structured fields, encoded/encrypted values, requests,
discovery/list descriptions and operator/upstream logs are outside this policy.
It is not arbitrary free-text redaction or prompt-injection prevention. Operators
must enumerate the fields to remove and use compatible tools; unsupported results
fail closed rather than being described as safely redacted. The original schema
is never rewritten or weakened to make a deletion pass.

## Optional OpenTelemetry call spans

The Agent Gateway starter can trace logical MCP tool calls when
`shenyu.plugins.agent.gateway.tracing.enabled=true`. Tracing is disabled by
default. Add the OpenTelemetry API/SDK to the gateway application and supply an
unambiguous `OpenTelemetry` Spring bean. The starter uses only the API; it does
not create, register globally, configure or close an SDK/exporter. Explicitly
enabling tracing without a usable bridge fails startup. A custom
`AgentMcpCallTracer` bean is an explicit alternative instrumentation opt-in.

Each authenticated, parsed `tools/call` creates one INTERNAL span named
`shenyu.agent_gateway.tools.call`. It ends once after response writing completes,
fails or is cancelled, not when the provider merely computes a result. Discovery,
listing, invalid requests and rejection before parsing do not create logical
call spans. Existing Metrics observations remain independent.

The only span attribute added by this bridge is `shenyu.mcp.outcome`, with the
existing bounded values `success`, `tool_error`, `rejected`, `server_error`,
`timeout` and `cancelled`. Business/server errors and timeouts set ERROR status;
other outcomes retain UNSET. No exception event, message or stack trace is
recorded. It does not collect tool names, RPC/request ids, identities, parameters,
results, credential headers or endpoint URLs. Application SDK resource attributes,
processors, sampling and other instrumentations remain the operator's responsibility.

To link a call to a trusted application tracing parent, explicitly provide an
`io.opentelemetry.context.Context` in Reactor Context keyed by that class:

```java
return chain.filter(exchange).contextWrite(context ->
        context.put(io.opentelemetry.context.Context.class, trustedParent));
```

The bridge copies only the parent span identity, not baggage or arbitrary context
data. It puts the child span context under the same key for tool execution, so
`Mono.deferContextual` can access it across scheduler changes. It never reads a
thread-local/global parent, installs a long-lived Scope, extracts caller tracing
headers or injects outbound HTTP headers. Without an explicit Reactor parent,
the call gets a root span; automatic Java-agent/Micrometer parent integration is
not implied. No SDK-wide Reactor hooks are installed.

For OTLP export, configure the application-owned SDK's exporter/processor, trusted
collector endpoint, TLS, credentials and shutdown/flush policy in the application.
Merely setting the gateway tracing flag or supplying a no-op API does not export
telemetry. There is no separate gateway retry, Token accounting or new metrics
exporter in this feature. Errors in the observation bridge do not fail tool calls.
