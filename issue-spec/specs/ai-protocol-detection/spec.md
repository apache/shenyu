# ai-protocol-detection

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9287

## Requirements

### Requirement: Shared AI request protocol detection and prompt injection

The gateway MUST resolve the client protocol from path, declared header hints and body shape in that order. Plugins MUST reuse the first resolution on the exchange and validate the fields they consume. Prompt MUST apply valid configured items to supported OpenAI Responses input. In conversion mode, the proxy MUST reject a request before any upstream call if automatic detection is required but inconclusive, or if the selected client protocol conflicts with a requirement established by Prompt or PII.

#### Scenario: S01 Path takes precedence

- **WHEN** the request path, after removing trailing slashes, ends in `/v1/chat/completions`, `/chat/completions` or `/v1/responses`
- **THEN** the case-sensitive suffix selects Chat for the first two paths and Responses for the third. A prefix such as `/team` is allowed. A conflicting body does not change the path decision.

#### Scenario: S02 Header hints are explicit

- **WHEN** the path has no match and a descriptor declares a nonempty set of header hints
- **THEN** that descriptor matches only if each named header contains the required exact value. One match selects the protocol. No matches allow body inspection. Neither built-in descriptor declares a header hint.

#### Scenario: S03 Ambiguity and invalid evidence

- **WHEN** a tier matches multiple descriptors or no tier matches
- **THEN** the result is unknown. A tie ends detection even if a weaker tier could choose one candidate. An empty body, a non-object root, duplicate keys, malformed JSON or trailing tokens provide no body evidence. A stronger match remains valid as an identity.

#### Scenario: S04 Body evidence

- **WHEN** neither path nor headers select a protocol and the body is a single valid JSON object
- **THEN** an array-valued `messages` field identifies Chat, including when `input` is present. Responses requires the presence of `input` and the absence of `messages`. All other shapes are unknown. Consumers still validate the values.

#### Scenario: S05 Exchange lifetime

- **WHEN** a plugin calls `resolve` again on the same exchange after a path or body rewrite
- **THEN** it receives the first result, including unknown. A separate exchange resolves independently. Reading the cached decision does not trigger detection. A one-off detection does not change the cache.

#### Scenario: S06 Selector defaults and explicit configuration

- **WHEN** the proxy merges plugin and selector settings
- **THEN** an omitted selector JSON `protocol` defaults to `openai-chat`. Explicit JSON `null`, an empty string and whitespace enable detection. A Java null in a configuration overlay inherits the previous value. A nonblank protocol selects the decoder subject to S09 and S12. An existing, different known detection result triggers a warning for a configured built-in protocol. Custom protocols do not trigger this warning.

#### Scenario: S07 Client protocol and request snapshot

- **WHEN** the proxy handles an ordinary or virtual-model request in conversion mode, or a caller supplies a parsed tree to `AiProxyEngine.execute`
- **THEN** a blank effective protocol requires a known detection result. An unresolved required protocol or invalid decoder input causes zero upstream calls. Direct engine callers must resolve the client protocol first. Retries and fallback keep the client protocol while provider conversion may change the target protocol. Each subscription takes an independent snapshot of a supplied tree. Later edits to the caller's tree cannot change that subscription's fallback input.

#### Scenario: S08 Bounded views and rejected bodies

- **WHEN** a publisher observes an empty body, invalid JSON, a non-object root or a shape unsupported by the resolved protocol's view
- **THEN** the view records the reason and retains the known protocol, using null for an unresolved identity. Once the conversion proxy reads an empty, invalid or non-object body, it publishes the unsupported view before returning HTTP 400 with zero upstream calls. An unchanged fingerprint and protocol reuse the generation. Changing either preserves the original `WIRE` view and supersedes earlier inspections. A Responses view requires a string or array `input` and no `messages`. It exposes structural metadata only.

#### Scenario: S09 PII request scanning

- **WHEN** request scanning is enabled and the protocol is unknown, the JSON is invalid or the selected profile cannot extract the required structure
- **THEN** PII never switches profiles. A fail-closed rule rejects the request before the next plugin. A fail-open rule passes the original body through this stage. For supported input, existing actions apply. A successful fail-closed request scan requires the same client protocol at the proxy. A conflict, including a custom decoder, yields HTTP 403 and zero upstream calls. Response-only and fail-open rules add no such requirement and preserve any Prompt requirement. Response selection still uses `choices` or `output`.

#### Scenario: S10 Responses string input

- **WHEN** a Responses request has a string `input` and at least one valid prompt item
- **THEN** Prompt wraps the original string in one user item and inserts each valid prefix or suffix once at its corresponding end. Text that resembles JSON, including `"{}"`, stays user text. Each pair requires nonblank content and role. Valid values keep their original whitespace.

#### Scenario: S11 Prompt configuration and array input

- **WHEN** Prompt reads plugin configuration or a rule handle and processes a Responses request
- **THEN** it evaluates `prepend` with `preRole` and `append` with `postRole` independently. A missing, null, empty or whitespace-only field disables that end. Array items retain their order between the valid prompt items. Prompt preserves tool argument strings, decimal precision, explicit nulls and unrelated field types in its rewritten output. With no valid item, missing or unsupported input, malformed JSON or a non-object root, Prompt forwards the original body.

#### Scenario: S12 Prompt and proxy must agree

- **WHEN** Prompt recognizes Chat or Responses on a valid JSON object and has at least one valid configured item
- **THEN** it requires that client protocol before attempting decoration, even if the expected field is absent. A conflicting default, explicit or custom decoder yields HTTP 403 before ordinary or virtual-model routing, with zero upstream calls. With matching protocols, Chat keeps the original message order between valid prompt items and Responses follows S10 and S11. An unknown protocol or no valid item adds no Prompt requirement. PII requirements remain independent. Native passthrough retains its compatibility checks and upload lifecycle without an extra subscription for detection.

#### Scenario: S13 Existing Java callers

- **WHEN** an integration calls `PiiProtocolProfiles.select(JsonObject)` or resolves a request-selected fallback
- **THEN** the public static single-argument selector keeps its return type and checks Chat first whenever `messages` exists. Invalid Chat data never falls through to Responses. Without `messages`, it checks Responses. Null and unsupported inputs yield null. The gateway's two-argument selector checks only the supplied protocol ID. The existing string-based call `resolveDynamicFallbackConfig(config, handle, null)` compiles without a cast and returns `Optional.empty()`.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9287#issuecomment-7889727659
