# mcp-upstream-protocol-profiles

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8785

## Requirements

### Requirement: Select a compatible upstream tools profile per binding

Admin and Gateway MUST interpret `aggregation.servers[].protocolProfile` identically. Omission selects `legacy-2025-06-18`. The only other identifier is `native-2026-07-28`. Explicit null, non-string, blank and unknown values MUST be rejected before persistence or catalog replacement. Both profiles use the same four-field service credential binding and deployment endpoint allowlist. A native binding MUST only publish callable input contracts.

A native catalog refresh MUST verify that `server/discover` advertises `2026-07-28` and the tools capability before `tools/list`. Each POST MUST carry its own protocol version and client capabilities, and mirror its method, version and applicable tool name in headers. Names requiring encoding use the MCP Base64 sentinel. The bounded adapter accepts JSON and single-final-frame SSE. It MUST accept only complete results, surface unsupported results as errors, and never replay a dispatched call. It MUST never initialize a session, send a session ID, perform GET recovery or delete a session.

Native resources are unsupported. A mixed catalog with resource aggregation enabled MUST skip native resource discovery and keep eligible legacy resources accessible. Native resource operations MUST fail before dispatch. The legacy profile retains its existing handshake, session and cleanup behavior.

Rule and identity grants MUST apply to both profiles. An admitted call retains its original binding and deadline until completion or cancellation, including through replacement and rollback. Independent gateways MUST be able to call the same native upstream without a shared protocol session. Diagnostics MUST describe each active binding's ingress and outbound versions, outbound profile, supported operations, results, response modes and known translation limits. These descriptors exclude endpoint credentials, agent identity and tool payloads.

The [versioned SDK evidence](../../../shenyu-plugin/shenyu-plugin-agent-gateway/src/test/interop/interop-evidence-v1.json) records the native JSON and SSE, legacy default and independent raw SSE paths for #8047 and preserves the historical #7424 observations.

#### Scenario: Select a profile

- **WHEN** a configuration is published, replaced, rejected or rolled back
- **THEN** a valid binding captures its original legacy or native profile, endpoint and identity policy throughout an admitted request

#### Scenario: Negotiate native tools

- **WHEN** a native SDK server advertises the supported version and tools capability
- **THEN** independent gateway instances list and call authorized tools using the declared JSON or single-final-SSE modes without legacy sessions or replay

#### Scenario: Validate advertised capabilities

- **WHEN** a tool needs parameter-header mirroring in a nested schema, including array items or local definitions
- **THEN** the native adapter rejects the tool page before publication and dispatch, while ordinary property names and literal annotation values remain usable

#### Scenario: Report unsupported interactions

- **WHEN** an upstream sends an unsupported result or loses its connection during a side-effecting call
- **THEN** the adapter returns an explicit bounded failure, releases request-owned resources, and does not repeat the business call

#### Scenario: Verify interoperability

- **WHEN** a contributor uses the versioned fixture and lockfile through the documented entry point
- **THEN** pinned SDK client and server exercise native and legacy traffic, operation counts and side effects without exposing credentials or tool payloads in capability reports

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8785#issuecomment-7281526234
