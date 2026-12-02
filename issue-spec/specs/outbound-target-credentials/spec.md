# outbound-target-credentials

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8749

## Requirements

### Requirement: Prepare and rotate target-bound outbound service credentials

A supporting provider MUST prepare versioned outbound credentials for an independently bound target away from request event loops, preserve protocol-specific authentication and transport ownership, and never expose secret values through errors or status. Opted-in AI and existing managed MCP consumers MUST preserve scope and target binding across rotation and retirement.

#### Scenario: Scoped HTTP credential

- **WHEN** the trusted selector, namespace, provider, configured endpoint, source and version agree
- **THEN** the AI HTTP adapter may use the prepared value at its existing authentication placement; a different binding or unsupported capability fails closed before sending it

#### Scenario: Rotation during a response

- **WHEN** the next version is prepared while a response is active
- **THEN** new admissions use the published version, the active subscription retains its admitted credential until completion, error or cancellation, and the transport retains ownership of pooled clients

#### Scenario: Failed or obsolete preparation

- **WHEN** secret resolution fails, an update becomes stale, or the selector is removed
- **THEN** do not expose store details, revive a removed configuration or give another target access to a previous credential

#### Scenario: Existing installations

- **WHEN** an installation uses a legacy MCP credential document, inline AI keys or inbound proxy-key authorization
- **THEN** its existing name, wire conventions, authorization and resource lifecycle remain compatible without an extra mandatory deployment dependency

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8749#issuecomment-7271762073
