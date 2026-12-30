# agent-gateway-http-identity-delegation

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8704

## Requirements

### Requirement: Opt-in target-bound HTTP tool identity delegation

**Opt-in rule policy and strict validation**

`AgentGatewayHttpToolConfig.Tool` MAY declare an optional `identityDelegation`
object with `audience`, ordered unique `scopes` (1..16), `credentialRef`,
`credentialVersion`, optional `ttlSeconds` (default 30, range 1..300), and
optional `requireTenant` (default `true`). Both Admin and gateway parsing MUST
reject malformed or unknown fields. Omitting `identityDelegation` MUST preserve
existing caller credential, cookie, `Principal`, and session stripping.

#### Scenario: Delegation disabled by default

- **WHEN** an HTTP tool omits `identityDelegation`
- **THEN** the child exchange strips caller `Authorization`, cookies, `Principal`, and web session as before

#### Scenario: Fail-closed when gateway delegation is not enabled

- **WHEN** an HTTP tool declares `identityDelegation` but no `AgentHttpIdentityDelegator` is configured
- **THEN** invocation fails before dispatching the downstream route with bounded reason `UNCONFIGURED`

**Trusted identity and versioned target-bound Ed25519 signing**

`tenant` and `subject` MUST be captured from the authenticated
`AgentMcpSecurityResolver` into `AgentToolInvocation`. Client arguments,
headers, and protocol metadata MUST NOT select or alter identity, audience,
endpoint, or delegation policy. The built-in `FileDelegationSigningKeyResolver`
and `JwtHttpIdentityDelegator` MUST load `<directory>/<credentialRef>/<credentialVersion>.json`
within the real mounted directory, enforce bounded file size and strict JSON,
verify exact `issuer`/`credentialRef`/`credentialVersion`/`tool`/`method`/`path`/`audience`
binding and `allowedScopes` containment, reject revoked or expired keys, and
issue a fresh per-invocation Ed25519 (`EdDSA`) JWT expiring at the earliest of
`now + ttlSeconds`, invocation deadline, and key expiry.

#### Scenario: Permitted user reaches protected backend

- **WHEN** an authenticated tenant/user invokes a bound HTTP tool with a valid key
- **THEN** the gateway sends `Authorization: Bearer <jwt>` to the approved route and the backend verifies signature, `iss`, `aud`, `exp`, `scope`, `tenant`, and `sub` to enforce record-level authorization

#### Scenario: Forged, cross-tenant, wrong-audience, revoked, or expired attempts

- **WHEN** a caller supplies forged tenant arguments/headers, accesses another tenant's record, uses a mismatched key/audience/scope, or presents an expired/revoked key or JWT
- **THEN** the gateway or protected backend rejects the request without granting access

#### Scenario: Concurrent identity isolation

- **WHEN** two distinct identities invoke the same delegated HTTP tool concurrently
- **THEN** each invocation receives its own freshly signed JWT and isolated request state without sharing credentials

**Final route binding, no replay, and bounded diagnostics**

When delegation is active, `HttpToolDispatchGuard` MUST verify across the
plugin chain, `DividePlugin`, and HTTP client transport that the approved route
path, HTTP method, selected upstream authority, and `Authorization` header are
not rewritten, while preserving downstream route authentication and
authorization. Credential acquisition failure, cancellation, deadline expiry,
or route/upstream mismatch MUST release resources and MUST NOT invoke or retry
the business route. Logs, metrics, and error messages MUST NOT expose bearer
tokens, private keys, file paths, or raw `subject`/`tenant`; deadline failures
map to HTTP 504 and JSON-RPC `-32025`. Remote MCP tools MUST retain their
existing fixed-service credential contract.

#### Scenario: Downstream path rewrite or retry attempt

- **WHEN** a downstream plugin attempts to rewrite a delegated tool's route or the HTTP client has retries configured
- **THEN** route drift is rejected before transport and retries are forced to `0` so at most one business request can occur

#### Scenario: Cancellation or credential failure before dispatch

- **WHEN** credential acquisition fails, times out, or is cancelled
- **THEN** resources are released and zero requests reach the business backend

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8704#issuecomment-7241942459
