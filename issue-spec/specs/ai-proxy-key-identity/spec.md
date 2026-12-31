# ai-proxy-key-identity

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9493

## Requirements

### Requirement: Bind an enabled proxy key to a selector-local routing identity

An operator MAY assign a tenant and subject to an internal proxy key ID in `modelRouting.proxyKeyIdentities` on a converted selector with `proxyEnabled=true`. Admission MUST verify the live key and binding scope before attaching that identity. Keep the mapping ID for observation and use the routed target credential upstream.

#### Scenario: Key-only admission

- **WHEN** an enabled key has a binding in its namespace and selector
- **THEN** admit the configured tenant and subject even if the mapping has no inline provider key.

#### Scenario: Identity conflict

- **WHEN** an existing verified identity disagrees with the binding or the mapping scope differs
- **THEN** deny access before dispatch. Caller-supplied tenant headers cannot select a grant.

#### Scenario: Revocation

- **WHEN** a mapping is disabled or a newer policy replaces a binding
- **THEN** reject the disabled key on its next use and prevent older snapshots from reusing withdrawn grants.

#### Scenario: Default policy

- **WHEN** no bindings are configured
- **THEN** keep the existing admission rules. An ordinary key alone supplies no routing identity.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9493#issuecomment-8143359770
