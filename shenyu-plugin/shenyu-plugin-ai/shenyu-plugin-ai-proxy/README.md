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

# AI Proxy

AI Proxy decodes a client AI request, selects a provider-native protocol, prepares
the upstream request, and returns the response in the client protocol. The engine
owns HTTP execution, retries, fallback, caching and observation. Protocol and
provider implementations describe their own formats and service behavior.

## Developer entry points

For metrics, audit records, and their coverage, see the
[AI Proxy observability guide](../../../docs/ai-proxy-observability.md).

The built-in implementations are the extension references:

| Task | Start here | What to learn |
| --- | --- | --- |
| Understand the public execution entry point | [AiProxyEngine](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/service/AiProxyEngine.java) | Request and response stages, execution ownership |
| Follow request planning | [AiExchangePlanner](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/service/planning/AiExchangePlanner.java) | Decode, route, prepare, and bind response adaptation |
| Add a native protocol | [OpenAiResponses](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/protocol/OpenAiResponses.java) | Envelope validation, decoded request fields, outgoing options, native response passthrough |
| Add protocol stream framing or inspection | [OpenAiChat](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/protocol/OpenAiChat.java) | SSE encoding, usage and completion inspection |
| Implement provider request construction | [OpenAi](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/OpenAi.java) | Defaults, model mapping, provider transformation, endpoint and authentication |
| Reuse request construction for a compatible service | [OpenAiCompatible](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/OpenAiCompatible.java) and [OpenAiProviderOptions](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/OpenAiProviderOptions.java) | Named profiles, native bindings and the built-in DeepSeek profile |
| Add a directional protocol conversion | [ConnectResponsesToChatConverter](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/conversion/ConnectResponsesToChatConverter.java) | Request conversion and the matching reverse response adapter |
| Register implementations | [AiProxyPluginConfiguration](../../../shenyu-spring-boot-starter/shenyu-spring-boot-starter-plugin/shenyu-spring-boot-starter-plugin-ai-proxy/src/main/java/org/apache/shenyu/springboot/starter/plugin/ai/proxy/AiProxyPluginConfiguration.java) | Protocol and provider beans collected by their factories |

## Request and response flow

```mermaid
flowchart TD
    A[Client protocol decoding] --> B[Native protocol routing or conversion]
    B --> C[Target protocol request preparation]
    C --> D[Provider request adaptation]
    D --> E[Transport execution]
    E --> F[Raw target protocol response inspection]
    F --> G[Provider response adaptation]
    G --> H[Optional reverse protocol conversion]
    H --> I[Client protocol response encoding]
    I --> J[Downstream response consumption]
```

The client protocol and target protocol can differ in one exchange. For example,
a Responses request uses the OpenAI provider's native Responses binding, while a
Responses request to the Chat-only DeepSeek profile uses a Responses-to-Chat
converter. Both paths use the same engine and transport.

The internal execution pipeline coordinates observation and caching, attempt
orchestration owns primary/retry/fallback transitions, and the attempt executor
owns one upstream subscription. Protocol and provider extensions can start from
the interfaces and built-in implementations above without following these
execution internals.

Programmatic integrations should construct the public execution facade through
`AiProxyEngine.builder(protocols, providers, routeResolver, transport)` and add
only the optional policies they need. Planning, coordination and attempt classes
are package-private implementation details; protocol, provider, converter and
transport contracts remain the supported extension surface. The builder is the
single Engine construction contract and owns defaults for optional policies.

## Extending a native protocol

Use [AiProxyProtocol](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/protocol/AiProxyProtocol.java)
and `OpenAiResponses` as the starting point:

1. Choose a unique `name()` and implement `matches()` to recognize the envelope.
   Matching also runs when a selector explicitly names the protocol.
2. In `decodeRequest()`, validate the envelope and populate the protocol,
   operation, raw body and a request-owned payload. Decode model, stream and token
   settings when present. Preserve an absent stream value so configuration can
   supply its default; keep the raw body and payload consistent.
3. Implement `prepareOutgoingRequest()` to map gateway options to native fields,
   such as Responses `max_output_tokens`. The engine calls this on the target
   protocol after routing/conversion and before provider preparation.
4. Choose response hooks according to the protocol. Native Responses currently
   uses default byte passthrough. `OpenAiChat.encodeResponse()` demonstrates
   protocol framing, while its `responseInspector()` attaches passive usage and
   completion inspection. Inspectors run on the raw target-protocol response;
   encoders run after provider adaptation and reverse conversion.
5. Register a protocol bean and declare a matching native binding in the provider
   capabilities. Set the selector's `protocol` and `provider` identifiers.

`AiProxyProtocolFactory.detect()` uses `detectionOrder()` when called directly.
Gateway requests with a blank protocol use the shared detector described below.
Exact response caching is an explicit opt-in; its existing native text Chat eligibility rules still apply.
Implement a converter only when clients need this protocol against an upstream
that speaks another protocol. Register its directional route and return the
request-scoped reverse response adapter together with the converted request.

## Extending a provider

Use [AiProxyProvider](src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/AiProxyProvider.java)
to choose the appropriate implementation path:

- For an OpenAI-compatible service, follow the existing DeepSeek registration:
  `new OpenAiCompatible("DeepSeek", OpenAiProviderOptions.deepSeek())`. A profile
  declares native protocol bindings, endpoint paths, authentication, model aliases,
  defaults and provider transformations. The built-in profile shows where vendor
  token and dialect differences belong.
- For independent request construction, implement `name()`, `capabilities()` and
  `prepareRequest()`. Return the upstream HTTP request together with its
  request-scoped response adapter; do not open the connection in this method.
- When no Provider response adaptation is needed, use
  `PreparedAiRequest.identity(upstreamRequest)`. When response adaptation needs
  request state, allocate that state during preparation and return the matching
  adapter in the same `PreparedAiRequest`.

`OpenAi.prepareRequest()` is the complete built-in reference: validate the
configuration and capabilities, prepare the provider payload, validate the final
stream setting and features, then construct the HTTP request. Its payload stage
applies defaults, model mappings and the selected native binding in that order.
Endpoint and authentication handling stay in the provider. Response adapters
transform the body lazily so the engine retains subscription and cancellation
ownership.

Register the provider as a bean with a unique provider identifier. The existing
factory collects provider beans and rejects duplicate normalized identifiers.
Native bindings declare accepted protocols; converters supply any supported
cross-protocol routes. Ordinary protocol and provider additions use the existing
engine, transport and synchronized selector configuration.

## Java API migration

This release intentionally consolidates the experimental AI Proxy Java extension
API. External integrations must migrate source code together with the gateway
artifact:

| Previous API | Replacement |
| --- | --- |
| `AiProxyProvider.buildRequest(request, config)` | Implement `capabilities()` and `prepareRequest(request, config)`; return `PreparedAiRequest.identity(upstreamRequest)` when no response adaptation is required |
| Public `AiProxyEngine` constructor overloads | `AiProxyEngine.builder(protocols, providers, routeResolver, transport)`, optional policy setters, then `build()` |
| `service.AiProxyConfigService` | `service.config.AiProxyConfigService` |
| `service.AiProxyAttemptEvent` | `service.event.AiProxyAttemptEvent` |
| `service.AiProxyAttemptListener` | `service.event.AiProxyAttemptListener` |
| `service.AiObservationSupport` | `service.observation.AiObservationSupport` |
| `service.AiUpstreamUsageTap` | Public `service.observation.AiUpstreamUsageTap` |

The `OpenAi(ProviderProfile)` constructor remains available. This does not retain
source or binary compatibility for implementations of the old Provider interface
or callers of the removed Engine constructors.

Exact response caching is also an explicit extension opt-in. An independent
custom Provider must override `isExactResponseCacheCompatible(targetProtocol)`
for every native target protocol it approves; the default is `false`.
`OpenAiCompatible` delegates this decision to its wrapped `OpenAi` profile.
Protocol compatibility, route eligibility, request shape and cache authorization
are still checked independently, so this hook alone never authorizes reuse.

Use the built-in tests as verification references:
[OpenAiResponsesTest](src/test/java/org/apache/shenyu/plugin/ai/proxy/enhanced/protocol/OpenAiResponsesTest.java),
[OpenAiTest](src/test/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/OpenAiTest.java),
[AiProxyProviderHttpTest](src/test/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/AiProxyProviderHttpTest.java)
and [AiProxyEngineOrchestrationTest](src/test/java/org/apache/shenyu/plugin/ai/proxy/enhanced/service/AiProxyEngineOrchestrationTest.java).
Check envelope validation, optional/default values, prepared requests, response
adaptation and source-data isolation. Streaming extensions also exercise framing,
error, cancellation and backpressure through the existing engine and transport.

## Protocol conversion with Connect

The AI Proxy uses `io.github.agentic-ai-java:connect:0.1.0` for JSON protocol
conversion and explicitly selected provider dialects. ShenYu remains the
reactive gateway, not an agent runtime. This integration supports OpenAI Chat
Completions and OpenAI Responses clients. The built-in OpenAI provider uses the
native `/v1/responses` endpoint; Chat-only providers use protocol conversion.
Selectors can also forward vendor-native HTTP requests using the caller's credentials.

## Vendor-native passthrough

Set the following handle on an AI Proxy selector and configure a matching rule.

```json
{
  "mode": "passthrough",
  "baseUrl": "https://vendor.example/api",
  "stripPrefix": "/claude"
}
```

A client can send `POST /claude/v1/messages?beta=true` with its own `x-api-key`
and `anthropic-version`. The vendor receives `POST /api/v1/messages?beta=true`
with those headers and the original body bytes. The selector supplies the scheme,
host and port. A missing `mode` or explicit `converted` selects the existing
conversion path. Upgrade all gateway nodes before enabling passthrough. Disable
passthrough selectors before downgrading. The native selector uses only the caller's
credentials. Configuring a mounted `credentialRef` or `credentialVersion` on
that selector is rejected when saved or loaded.

The optional prefix consists of literal, unreserved path segments such as
`/team/claude`. Omit it to keep the entire path. An exact match maps to the
base directory with a trailing slash. A prefix matches once at a segment
boundary. A mismatch returns 400. The raw query preserves ordering, repeated
keys, empty values and credentials. The built-in transport forwards end-to-end
headers including `Authorization` and `x-goog-api-key`. It removes connection
headers and derives `Host` from the vendor URL. The same forwarding rules apply to
`traceparent`, `tracestate` and `baggage`.

| Feature | Passthrough | Converted |
| --- | --- | --- |
| Credentials and path | Caller headers, query and native endpoint | Configured credentials, optional proxy-key mapping and provider bindings |
| Request and response bodies | Stream bytes, including vendor HTTP errors, redirects and SSE | Apply the selected protocol and provider transformations |
| Prompt, request/response transformers, PII and sensitive-word policies | Admin rejects potentially overlapping enabled selectors. A gateway that receives overlapping updates rejects a matched conflicting request before sending it upstream. | Configured policies apply |
| Retries | Same endpoint after a vendor 429 and a complete upload, under the streaming retry budget and status replay policy | Existing status and transport retry policies |
| Model overrides, provider fallback, structured-output repair, response caching | Disabled | Available under their existing configuration |
| Usage observation | Bounded inspection of JSON and SSE from the native Chat Completions and Responses paths. Other paths, including Anthropic Messages and Gemini, report unsupported usage. | Existing provider and protocol support |
| Token limiting | Existing admission and output-token accounting for formats the limiter understands, including Chat and Responses | Existing limiter behavior |

Keep policies that change message content on separate routes. Appending a prompt
message changes the JSON received by the vendor. Admin checks enabled selector
scopes in the same namespace, including selectors with no enabled rule yet.
Admin compares consecutive fixed URI segments from the start of each path,
recognizing ASCII letters, digits, underscores and hyphens.
For example, `/claude/a/**` and `/claude/b/**` can coexist, while
`/claude/**` and `/claude/b/**` can match the same request. More complex
conditions, or an enabled path-rewrite selector, can prevent that check from
establishing separation. The error identifies both selectors.

The built-in transport limits uploads to 5 MiB or the configured positive
`maxRequestBytes`, whichever is smaller. If a chunked upload crosses the limit,
the vendor may already have received earlier chunks. The gateway returns 413
while it can still set the response status. Redirects are returned to the caller.
The first upload streams immediately. When status replay is permitted, the gateway
keeps a bounded copy for retrying a vendor 429. It honors Retry-After and the
shared request deadline. While deciding whether to retry, the gateway keeps up to
16 KiB of the 429 response. If the retry delay no longer fits, it returns the
original 429 with its headers and body. Larger 429 responses stream to the
client as soon as they cross the limit.
A 5xx, a connection failure or an interrupted SSE stream never triggers a resend.
Custom transports must implement streaming uploads to serve passthrough selectors.
Earlier gateway filters still apply. In the default bootstrap, the upload-size
filter reads multipart form bodies before plugin execution.

## Responsibility boundary

| Concern | Connect | ShenYu |
| --- | --- | --- |
| Protocol semantics | Convert request/response JSON, messages, tool definitions/calls, reasoning, finish reasons and usage | Validate the HTTP request envelope and select the client protocol |
| Provider dialect | Apply an explicitly selected profile, such as DeepSeek Chat | Resolve provider, routed model and gateway parameter overrides |
| Conversion losses | Produce structured diagnostics and enforce the `SAFE` loss policy | Classify failures and log diagnostic codes without request content or secrets |
| Request context | Retain tool-name/type mappings needed for response restoration | Allocate one context per request and bind it to the matching response |
| Streaming | Convert JSON chunks into protocol events and finalize conversion state | Parse/frame SSE bytes, validate content type, preserve backpressure and cancellation, enforce conversion limits |
| Gateway execution | No networking or gateway policy | Configuration synchronization, selector/rule matching, credentials, endpoints, Reactor Netty transport, HTTP status/headers, retries and fallback |
| Billing and agents | Normalize usage; no charging or tool execution | Billing/quota policy remains a gateway concern; this change adds no billing system or agent/tool execution |

Native request preparation belongs to the target protocol. Connect owns
cross-protocol conversion and explicitly selected provider dialects. A provider
declares each native protocol's endpoint and composable request transformer; a
library codec alone does not define endpoint or authentication contracts.

## Exchange lifecycle

1. ShenYu resolves global/selector configuration, proxy credentials and fallback.
2. The protocol decoder validates the envelope and retains the original payload.
3. ShenYu prefers a provider-native target protocol and otherwise selects a
   converter. The target protocol prepares its outgoing payload after routing.
4. The provider applies gateway overrides and its target-protocol binding. A
   selected Connect provider profile runs once after protocol conversion, then
   ShenYu applies the configured request-body patch for the native target protocol.
5. ShenYu constructs the HTTP endpoint and authorization headers and sends the
   request through its existing reactive transport.
6. For cross-protocol routes, the request-bound response adapter uses the same
   context to convert successful Chat responses back to Responses, including
   custom-tool restoration. Native routes, HTTP errors and Chat client responses
   remain passthrough.
7. For streams, ShenYu incrementally frames upstream SSE; Connect consumes JSON
   chunks; ShenYu emits `event: <type>` and `data: <json>` Responses SSE frames.
   Stream state is allocated per subscription, including retries. Finalization
   runs only on normal completion, never cancellation or transport failure.

## Plugin defaults and selector overrides

AI Proxy accepts defaults in the plugin's existing `config` JSON, synchronized
from Admin. For example:

```json
{
  "provider": "OpenAI",
  "baseUrl": "https://api.openai.com",
  "apiKey": "<upstream-api-key>",
  "model": "gpt-4o-mini",
  "maxTokens": 1024
}
```

A selector can then use `{}` to inherit these connection/model settings, or
supply a partial handle such as `{"model":"another-model"}`. Non-null selector
values take precedence. Existing selector defaults for temperature (`0.8`),
stream (`false`) and protocol (`openai-chat`) retain their current precedence;
set those selector fields explicitly when a route needs different behavior.

Plugin updates replace the defaults rather than retaining omitted fields.
Blank, `null` or `{}` configuration clears the previous connection/model values;
disabling or deleting the plugin also clears its defaults. Each request receives
a copy, so request-specific proxy credentials do not alter later requests.
Malformed or invalid plugin configuration is rejected without replacing the
last valid defaults. The handler logs known rejections at WARN with a fixed
reason and plugin/namespace IDs. Unexpected runtime failures during candidate
validation are rejected at ERROR with a fixed reason and the exception class,
without logging the configuration, exception message or stack trace. This also
applies during initial synchronization: these validation failures are handled
locally and do not fail the synchronization callback.

Optional maxTokens must be positive and temperature must be finite and non-negative.
A nonblank baseUrl must be a syntactically valid HTTP(S) URI with a host, without
userinfo, query or fragment, and with either no port or a port from 1 to 65535.
This common address constraint also applies to custom providers. Blank or omitted
defaults are still allowed; required fields are checked when preparing requests
after merging defaults and selector configuration. Provider profile query
parameters and authentication are assembled separately and remain supported.

Rejecting defaults does not roll back the Admin configuration or stop the shared
`BaseDataCache` from receiving the raw plugin data. The saved configuration, raw
cache and handler's accepted defaults may therefore differ after a rejection.
Use the handler's `action=rejected` log and IDs to diagnose this difference;
there is no Admin rejection acknowledgement in this change. The log guarantees
above cover the handler's rejection logs, not other subscribers' existing logs.

Defaults belong to the handler/resolver instance wired by the starter; separate
application contexts do not share plugin configuration through a process-wide
`Singleton`. Programmatic construction must pass the same `AiProxyPluginHandler`
to `new AiProxyConfigService(handler)` and the plugin.
The starter passes the runtime Provider and Protocol factories to the handler,
so unregistered nonblank names are also rejected before publishing defaults.
The no-argument constructor remains available for programmatic compatibility.
It logs one WARN per instance to indicate that runtime registries are unavailable:
it validates parsing and the common field constraints, while names are checked
when requests are prepared. Programmatic callers can pass both runtime factories
to enable name validation at update time as well.

## Exact response caching

An opt-in, tenant/subject-isolated local cache is available for explicitly approved,
bounded nonstreaming text Chat routes. It is disabled by default and requires an
application-owned cache authorization adapter; diagnostic identity and client
headers do not authorize reuse. Streams, tools, sessions, fallback and unsupported
payloads bypass. Custom Providers default to ineligible and must override
`isExactResponseCacheCompatible(targetProtocol)` to opt in for an approved native
protocol. When the cache component is configured, `Snapshot.bypasses` counts every
request forwarded without a cache lookup or fill, including requests rejected by
these eligibility checks and requests bypassed because fill capacity is exhausted.
See [configuration, isolation and lifecycle limits](../../../docs/ai-exact-response-cache.md).

Semantic matching is a separate opt-in layer over the same exact entries. A
semantic hit only selects an exact cache key, so isolation, header filtering and
replay rules are unchanged. It requires an embedding provider and a bounded local
index and is disabled by default. See
[the semantic matching contract](../../../docs/ai-semantic-response-cache.md).

## Configuration and use

Add the existing AI Proxy starter to the gateway. Its configuration registers
both `openai-chat` and `openai-responses` protocol implementations.
Set the selector handle's existing `protocol` field explicitly for a Responses
route; the default remains `openai-chat` for compatibility. For example:

```json
{
  "provider": "OpenAI",
  "baseUrl": "https://api.openai.com",
  "apiKey": "<upstream-api-key>",
  "model": "gpt-4o-mini",
  "protocol": "openai-responses",
  "stream": false
}
```

Route a client request such as the following to that selector:

```json
{
  "model": "client-model-alias",
  "input": "Explain reactive backpressure briefly.",
  "max_output_tokens": 128,
  "stream": true
}
```

The OpenAI upstream receives Responses `input` and `max_output_tokens` at
`/v1/responses`. A Chat-only upstream receives converted `messages` and its
configured token field at its Chat endpoint. An explicit client `stream` setting
takes precedence over the configured default. Existing `maxTokens` and
`temperature` gateway overrides apply to the selected target protocol.

The effective client `protocol` has two states.

**Configured**. Omitting `protocol` from a selector JSON object applies the
selector default `openai-chat`, overriding even a different plugin default.
Any nonblank value selects the client protocol used to decode requests and
encode responses. The provider chooses the upstream protocol, natively or
through a converter. Detection never overrides the configured client protocol.

Earlier plugins detect the protocol without the proxy selector. Two cases
require the proxy to use that same client protocol. The prompt plugin has
at least one nonblank role and content pair and recognizes the protocol,
or a request PII scan succeeds with `failClosed=true`. Either requirement
applies independently. A conflicting client protocol, including a custom
protocol, returns HTTP 403 before ordinary or virtual-model routing. Without
either requirement the configured decoder remains authoritative. A mismatch
with a configured built-in protocol also produces a warning.

**Blank**. An empty or whitespace-only string enables detection. The selector
JSON reader converts an explicit `"protocol": null` to an empty string, which
also enables detection. The shared detector checks the request path, exact
header hints and body shape in order. Only a level with no candidates falls
through. Ambiguous or unknown requests fail before reaching the upstream.

Ordinary requests reuse the parsed payload for the request view, fallback
selection and engine planning. When callers pass a parsed JSON tree to
`AiProxyEngine.execute`, each subscription takes a deep copy so later changes
by the caller cannot alter fallback input. Virtual-model routing parses the body again
for admission and routing checks. Direct callers of `AiProxyEngine.execute`
or `buildRequest` must supply a resolved client protocol. The engine rejects
null or blank protocols without trying a second body-shape match.

### Per-protocol request-body overrides

Stable, cross-provider options should continue to use typed fields such as
`maxTokens`, `temperature` and `stream`. Provider-specific or experimental fields
can be added through `requestBodyOverrides`, keyed by the native target protocol:

```json
{
  "provider": "OpenAI",
  "protocol": "openai-chat",
  "requestBodyOverrides": {
    "openai-chat": {
      "reasoning_effort": "high",
      "parallel_tool_calls": true,
      "metadata": {
        "tenant": "example"
      }
    },
    "openai-responses": {
      "reasoning": {
        "effort": "medium",
        "summary": "auto"
      }
    }
  },
  "requestBodyForceOverride": false
}
```

The key is the final provider-native protocol, not necessarily the client
protocol. For example, a Responses client routed to the Chat-only DeepSeek
provider uses the `openai-chat` patch after Responses-to-Chat conversion.

Patches run after typed protocol overrides and provider transformation. Plain
JSON objects merge recursively. Arrays, scalars and type mismatches are treated
as a single value. Patches deeper than 16 nested JSON levels are rejected before
merging to protect request processing from unbounded recursion. With
`requestBodyForceOverride` unset or `false`, existing
request or typed-option values win and the patch only fills missing fields. With
it set to `true`, patch values replace existing values. Therefore a forced patch
can intentionally replace the provider field generated from `maxTokens`; use
typed options for ordinary configuration and reserve forced patches for advanced
provider-specific behavior.

Final capability and streaming-consistency validation runs after the patch. A
patch cannot silently enable an unsupported feature or change the streaming mode
already selected by routing and retry policy. Request-body values are not printed
by configuration `toString()` methods; only configured protocol names are shown.

The existing `DeepSeek` provider identifier selects Connect's DeepSeek Chat
profile. Other compatible identifiers (`ALiYun`, `OpenAPI`, `Moonshot`) remain
generic; neither URLs nor model names are used to guess a dialect. DeepSeek's
profile maps token-limit and reasoning/thinking fields and rejects incompatible
thinking/tool configurations rather than silently changing their meaning.

## Provider profiles and capabilities

The explicit Provider registry remains the extension point. Built-in identifiers are
`OpenAI`, `OpenAICompatible`, `DeepSeek`, `ALiYun`, `OpenAPI`, and `Moonshot`; separators
and case are normalized by the registry. Both existing client protocols are supported.
The protocol decoder also declares the request operation (`CHAT_COMPLETION` or
`RESPONSE`), so a profile can restrict operations separately from protocol support.
The built-in OpenAI provider declares both `openai-chat` and `openai-responses`;
compatible and DeepSeek providers remain Chat-only unless explicitly configured
with another native protocol binding.

`AiProviderCapabilities` maps each native protocol to an `AiProviderProtocolBinding`,
which owns that protocol's endpoint path and provider request transformer. The transformer
receives an `AiProviderRequestContext` containing the provider, target protocol, mapped
model, normalized request and resolved configuration. Transformers can be composed, so
field renames, nested provider structures and model-specific behavior stay in the binding
instead of adding one option field per difference. Its binding keys
are the single source for `protocols()` and the default `supports()` implementation; a
provider does not maintain a second protocol-name set. Capabilities also declare streaming,
function/custom tools, JSON mode, JSON schema output, stream usage and audio output.
The engine validates decoded protocol, operation and effective
stream settings before invoking any provider, including custom implementations.
Providers also validate the final converted payload, including provider defaults. Unsupported
features or operations fail as request errors before HTTP execution. Generic capabilities
describe the service, not a guarantee for every model it hosts; configure a narrower
profile for a model or deployment with additional restrictions. Unknown fields that
need no transformation remain in the payload.

Built-in profiles enumerate their supported operations and features explicitly. Adding
an enum value does not enable it for existing profiles; review and opt in each profile.

OpenAI now emits one Chat token-limit field, `max_completion_tokens`. When both token
fields are supplied, the modern field takes precedence; gateway `maxTokens` overrides
it. This follows the [OpenAI Chat API](https://developers.openai.com/api/reference/resources/chat/subresources/completions/methods/create).
Generic compatible profiles preserve the client's field choice unless configured
otherwise. A custom binding can append a transformer with
`withRequestTransformer(...)`; it runs after any selected Connect dialect and after
Responses-to-Chat conversion. DeepSeek uses
its existing Connect profile, including token and thinking mappings. Its Chat capability
profile accepts function tools and JSON mode and rejects JSON-schema output, custom
tools and audio output, following the [DeepSeek Chat API](https://api-docs.deepseek.com/api/create-chat-completion/).

Provider paths may be relative to a base URL, or the base URL may already include the
complete configured operation path. `/v1` is not appended twice. DeepSeek uses
`/chat/completions`, including when the configured base URL ends in `/v1` or `/beta`.
Base URLs retain the existing HTTP(S), no-userinfo/query/fragment restriction; profile
query parameters are encoded separately. Header credentials support arbitrary header
names and prefixes (including Bearer); query credentials and unauthenticated local
services are also available. Generated content-type, accept and credential headers
replace conflicting profile headers case-insensitively.

Register another Chat-compatible service as a Spring bean using the built-in
DeepSeek profile and registration as the reference described above. Set the
selector's `provider` to the registered identifier, its `baseUrl` to the service
base URL and its `apiKey` to the credential. The profile also works with a collection-based
`AiProxyProviderFactory` without Spring. The `OpenAi(ProviderProfile)` constructor
remains available; custom Provider implementations follow the migration contract above.

Model precedence is configured routed model, then client model, then profile default.
Alias mapping applies to the selected model. Defaults fill only absent fields; explicit
client values survive unless a gateway override is configured. Defaults cannot replace
`messages`, `input`, `stream` or internal fallback configuration. Streaming selection
therefore remains consistent with Engine retry/response policy. A Connect dialect
that changes the selected streaming mode is rejected before HTTP execution. Profile maps and defaults
are copied and per-request changes do not mutate the registered profile. Profile string
representations omit headers, query values and body defaults.

Provider response differences remain in the request-bound Connect response adapter or
the `PreparedAiRequest.responseAdapter()` returned by `AiProxyProvider.prepareRequest`.
DeepSeek Chat response fields, including
`reasoning_content` and vendor usage fields, remain passthrough for Chat clients; Connect
converts reasoning and usage for Responses clients. Providers do not open connections,
configure pools/timeouts, write client responses, or implement retry/fallback policy.

## Compatibility and limits

- Existing Chat routes retain their protocol identifier, upstream endpoint,
  credential handling, response bytes and SSE framing. Requests remain byte-for-byte
  unchanged when no gateway override, stream-usage addition or provider adaptation
  changes the payload; generic extension fields are retained on identity conversion.
- Conversion uses Connect's `SAFE` policy. Error-level losses, including Responses
  conversation state that cannot be represented by Chat, fail with HTTP 400 before
  sending a request. Warning-level conversions are permitted and logged by code.
  This is not a stateful Responses API service or hosted-tool implementation.
- Complete Responses conversion buffers at most 5 MiB. Streaming Responses
  conversion accepts at most 5 MiB of cumulative framed upstream data because the
  codec retains output/tool state. Existing Chat passthrough has no new cumulative
  response limit. Oversized conversions fail; after commitment the stream aborts.
- Successful conversion removes stale length/digest/ETag headers. Upstream HTTP
  errors retain their original status/body. Conversion errors are not retried;
  ShenYu's existing transport/status retry and fallback rules remain in force.
  No retry or fallback occurs after a converted response event reaches the client.
- Retry replay is bounded by a shared request deadline and configurable by failure
  stage, operation, and provider replay-safety declaration. By default ambiguous
  transport failures—including post-execution stream idle and response-size
  failures—are replayed only for requests without tool-bearing fields. Fallback
  uses the same replay policy as another upstream execution; an explicit `NEVER`
  policy blocks fallback as well as retry.
  `Retry-After` (delay-seconds or HTTP date), capped exponential backoff, and
  bounded jitter are applied together; an over-limit Retry-After stops replay
  rather than retrying earlier than the upstream allows. Primary retries and
  fallback share the deadline and attempt limits. Attempt events expose attempt
  identity, phase, reason, and the bounded Retry-After fact to an optional
  listener bean.
- Usage conversion is not billing. Provider charges and gateway quotas must not
  be inferred from synthetic or missing usage values.

Existing conversion routes require no selector-data migration. Fresh-install and
upgrade SQL provide the two optional passthrough form fields. Existing Chat routes need no
change except for OpenAI token-field normalization described above. Responses routes
opt in through the selector handle; DeepSeek routes should review the capability and
dialect validation. Roll back by reverting the
integration commit and restoring any opt-in selectors to `openai-chat`.

## Managed outbound credentials

An OpenAI selector can opt into a versioned credential mounted on its gateway.
For example, mount the trusted credential directory and configure
`shenyu.plugins.ai.proxy.credential-directory=/run/secrets/shenyu-ai`.
The process needs read access to the mount. An application can supply its own
single `OutboundCredentialProvider` bean instead. The default configuration
starts no credential worker and ordinary inline keys continue to work.

For a selector with ID `orders-chat` in namespace `tenant-a`, put these fields
in the trusted selector handle (alongside its ordinary model/protocol fields):

```json
{
  "provider": "OpenAI",
  "baseUrl": "https://models.example/v1",
  "model": "orders-chat",
  "credentialRef": "orders/account",
  "credentialVersion": "v1"
}
```

Mount `orders/account/v1.json` with the following shape. Supply the actual key
through the deployment's secret management:

```json
{
  "name": "orders-chat",
  "namespaceId": "tenant-a",
  "endpoint": "https://models.example/v1",
  "provider": "openai",
  "credentialRef": "orders/account",
  "credentialVersion": "v1",
  "apiKey": "<deployment-provided key>"
}
```

Use the actual namespace and selector IDs generated by Admin. A missing source,
an incomplete reference, a selector-local inline key, an unsupported provider,
or inbound proxy-key mode on the same managed selector prevents forwarding with
the managed credential. The protocol adapter retains its existing authentication
placement. Existing proxy-key mappings and managed MCP bearer files keep their
own formats.

For rotation, mount the independently bound `v2.json` first, then update
`credentialVersion` to `v2` on the selector. Preparation runs on a bounded
gateway worker. A version is immutable: use a new version to reload changed
contents. Requests already admitted retain their version. While preparing or
after a failed rotation, the previous version remains eligible only for the
same namespace, selector, provider, endpoint and reference. A change to any of
those security boundaries fails closed until a matching document is ready.
Remove or disable the selector to stop new admissions immediately; previously
admitted operations retain their credential through termination. Switching
credential references retires the previous reference even when the new source
is unavailable. Changes reach each gateway through its normal data-sync channel.

## Tenant virtual models

Two tenants can call the same `model` alias and use separate upstream models and
credentials. Each caller needs an authenticated tenant and subject. Configure the
Agent Gateway LLM security integration with an authoritative tenant resolver before
AI Proxy, or bind a proxy key to an identity in the selector as shown below.
AI Proxy ignores caller-supplied tenant headers.

Tenant model routing uses converted mode. Admin rejects a selector that combines
`modelRouting` with `mode: passthrough`, which forwards directly to a vendor.
If a gateway receives both settings during synchronization, it rejects the
request before contacting the vendor.

Upgrade all serving gateways and the Admin database before enrolling a selector.
Send the normal Admin selector update (`PUT /selector/{id}`), including its existing
selector fields. The `handle` field is a JSON-encoded string. The following is its
decoded value. The nested policy can be edited through the Admin API.

```json
{
  "modelRouting": {
    "revision": 1,
    "targets": {
      "east": {
        "provider": "openai", "baseUrl": "https://east.example/v1", "model": "chat-east",
        "credentialRef": "east", "credentialVersion": "v1", "enabled": true,
        "cooldownMillis": 5000, "protocols": ["openai-chat"],
        "capabilities": ["TEXT_INPUT", "TEXT_OUTPUT", "STREAMING", "TOOL_CALLING", "JSON_SCHEMA"]
      },
      "west": {
        "provider": "deepseek", "baseUrl": "https://west.example", "model": "chat-west",
        "credentialRef": "west", "credentialVersion": "v1", "enabled": true,
        "cooldownMillis": 5000, "protocols": ["openai-chat"],
        "capabilities": ["TEXT_INPUT", "TEXT_OUTPUT", "STREAMING"]
      }
    },
    "tenants": {
      "team-a": {"chat": {"east": 3, "west": 1}},
      "team-b": {"chat": {"west": 1}}
    }
  }
}
```

To bind a proxy key, set `"proxyEnabled": "true"` on the handle and add
`"proxyKeyIdentities": {"key-id": {"tenant": "team-a", "subject": "client-a"}}`
inside `modelRouting`. Replace `key-id` with the Admin mapping's internal ID.
Keep the raw proxy key out of the policy. Increase `revision` whenever bindings change.
The gateway validates the key in `X-API-KEY` against this selector and namespace.
An existing trusted identity must match the binding. An unbound key still requires
a trusted tenant and subject. With bindings enabled, upstream requests always use
the target's mounted credential, so the proxy mapping can omit its upstream key.

Under `shenyu.plugins.ai.proxy.credential-directory`, provide one mounted credential
per target. For example, `east/v1.json` has the following shape. Set `name` to the
actual selector **ID**. Each file is verified against its owner, namespace, provider,
endpoint, reference and version before the revision can serve traffic. The existing
secret provider supplies the key locally on each gateway.

```json
{
  "name": "your-selector-id", "namespaceId": "your-namespace-id",
  "provider": "openai", "endpoint": "https://east.example/v1",
  "credentialRef": "east", "credentialVersion": "v1",
  "apiKey": "<provided by the deployment>"
}
```

For a Chat request such as
`{"model":"chat","messages":[{"role":"user","content":"Hello"}]}`,
`team-a` uses a 3:1 primary selection sequence while both targets are eligible.
`team-b` can call only `west`. Streaming, tools, structured output and modalities
must be supported by the target's registered provider and by its model declaration.
If the example request includes tools, only `team-a` has a compatible target.
When an upstream prompt plugin attaches a selected release, its trusted namespace and
tenant must match the request. Both the initial target and any fallback must use a
model listed by that release for its model family. Clients cannot set these facts
through a request header or JSON field.

| Provider | Native entry protocols | Model declarations |
| --- | --- | --- |
| OpenAI | `openai-chat`, `openai-responses` | Streaming, tools and custom tools, JSON mode/schema, stream usage, text/image/audio input and text/audio output, as supported by the actual model |
| DeepSeek | `openai-chat` | Streaming, function tools, JSON mode, stream usage, text input and text output, as supported by the actual model |

Use `STREAMING`, `TOOL_CALLING`, `CUSTOM_TOOLS`, `JSON_MODE`, `JSON_SCHEMA`,
`STREAM_USAGE`, `TEXT_INPUT`, `IMAGE_INPUT`, `AUDIO_INPUT`, `TEXT_OUTPUT` and
`AUDIO_OUTPUT` for the corresponding declarations. `JSON_SCHEMA` is an operator
assertion for the configured model. The router recognizes scalar, object and array
types, nested properties/items, required fields, enums, boolean additional-properties
settings, titles and descriptions. It rejects unrecognized schema keywords, including
references, before dispatch. The provider performs the actual constrained generation.
Enrolled targets use native protocol bindings and require an exact model. Raw outbound
body patches and caller-supplied fallback configuration are incompatible with this mode.

### Model discovery

Set `"modelDiscoveryEnabled": true` alongside `modelRouting` on a converted selector
and match `GET /v1/models` or `GET /v1/models/` with the same selector and authentication rules as chat.
Discovery is off by default. The caller needs a verified tenant and subject.
For the example above, `team-a` can discover `chat` while a suitable target is available.

```json
{"object":"list","data":[{"id":"chat","object":"model","created":0,"owned_by":"shenyu"}]}
```

The gateway lists aliases in sorted order using the selector protocol (OpenAI chat
by default), `TEXT_INPUT` and `TEXT_OUTPUT` capabilities, prompt restrictions,
available credentials and current cooldowns. The list is independent of the selector's
`stream` default. Chat checks `STREAMING` when the effective request uses streaming.
An unregistered protocol returns `503`. A caller with no eligible aliases receives
an empty `data` array. List responses use `Cache-Control: no-store`.

Discovery preserves the routing order and skips provider calls and AI Proxy's LLM
metrics. If Agent Gateway already classified the route as LLM traffic, its own
request metrics include discovery. Evaluation sampling skips all events with
zero model attempts.

### Target availability and policy updates

A 429 starts a cooldown for that tenant and target across its aliases on this gateway.
The cooldown is the longer of the configured interval and the positive upstream
`Retry-After`, capped at five minutes. Updating weights preserves this health state
for unchanged bindings, including throttles reported by requests already in flight.
A restarted gateway starts with fresh health state. The existing deadline, attempt budget and replay safety apply to retries and
fallback. An interrupted response stream terminates on its original upstream.
The exact response cache is bypassed for routed calls. Attempt observations include
the actual provider/model and separate route facts for alias, target ID and policy
revision. They can be consumed without using tenant or model IDs as metric labels.

Change target membership, weight or credentials by publishing a higher revision.
An identical revision can be delivered again. Removing or disabling a target
prevents new attempts under a stale grant. To withdraw all grants, publish a higher
revision with empty targets and tenants. To roll back, publish the desired contents
at a higher revision with credentials currently authorized on every serving gateway.
The complete opted-in handle is limited to 4,000 UTF-8 bytes. Unenrolled selectors
continue to use their existing static provider configuration.
