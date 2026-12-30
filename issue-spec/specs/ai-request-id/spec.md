<!-- issue-spec:type=SPEC id=SPEC-9174001 version=1 -->
# ai-request-id

Implementation task: [TASK-9176001](https://github.com/apache/shenyu/issues/9176).

## Purpose

Define the long-lived behavior contract for the gateway-owned AI logical request
id and its correlation across AI governance, upstream attempts, access logs and
Admin metadata.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9174

## Requirements

### Requirement: One bounded gateway-owned AI request id

When the `aiRequestId` plugin is enabled and matches a request, the gateway MUST
establish one gateway-owned logical request id before AI governance and upstream
stages and MUST expose it through the canonical response header
`X-Shenyu-Ai-Request-Id` before response commitment, including before the first
SSE byte. The same id MUST be available from the exchange/Reactor context to
access logs and to AI/MCP terminal and attempt observations. The id MUST be
1-128 characters from `[A-Za-z0-9._:-]`; an existing compatible context MUST be
reused, while a blank, unsafe or overlong id MUST be replaced with a fresh
gateway id and a warning that never logs the rejected value. Caller-supplied ids
MUST be ignored and MUST NOT be forwarded upstream. When the plugin is not
enabled or does not match, no canonical header or generated id MUST be added.

#### Scenario: Generate and expose the canonical id

- **WHEN** an enabled `aiRequestId` rule matches an LLM request
- **THEN** the response carries `X-Shenyu-Ai-Request-Id` with the same bounded id
  stored in `AgentRequestContext` and used by logging and terminal/attempt
  observations, before response commitment including streaming responses

#### Scenario: Reuse across AI stages, retries and fallback

- **WHEN** Agent Gateway's LLM rules or standalone AI Proxy process a request
  that already has a compatible installed context
- **THEN** they retain the logical request id, retries and fallbacks keep the
  same id while attempt indexes remain distinct, and Agent Gateway's legacy
  request-id header carries the same value when both headers are returned

#### Scenario: Invalid existing id replacement

- **WHEN** the subscription context carries a blank, unsafe or overlong id
- **THEN** the gateway replaces only the id with a fresh bounded id, logs a
  warning without the rejected value, and preserves other context facts such as
  tenant, subject, target and attribution

#### Scenario: Rejection stays correlated

- **WHEN** a matched `aiRequestId` rule handle fails validation
- **THEN** the plugin still installs the id and returns the canonical header
  before rejecting the request, so the rejection appears in access logs and can
  be correlated

#### Scenario: Agent Gateway MCP and child invocations

- **WHEN** Agent Gateway processes a top-level MCP rule or dispatches an HTTP
  tool child invocation
- **THEN** top-level MCP keeps its own entry id outside the canonical header
  contract, and child invocations copy the parent context and skip id generation

#### Scenario: Access log correlation

- **WHEN** an access log is written on a response, error or grouped-response
  path
- **THEN** `ShenyuRequestLog.requestId` contains the installed logical id, or
  null when no context was installed

#### Scenario: Admin validation and seed metadata

- **WHEN** an Admin rule is created, updated or imported for `aiRequestId`
- **THEN** unknown fields and non-boolean `responseHeaderEnabled` values are
  rejected before persistence or events, and every maintained init and upgrade
  SQL dialect seeds the plugin (sort 168, disabled by default) with consistent
  handle, namespace-plugin relation, resource and permission rows
