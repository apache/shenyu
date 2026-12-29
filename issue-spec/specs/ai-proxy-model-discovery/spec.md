# ai-proxy-model-discovery

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9493

## Requirements

### Requirement: List eligible chat aliases for the authenticated tenant

A converted selector with model routing MAY enable `modelDiscoveryEnabled`. On that selector `GET /v1/models` MUST apply normal admission and return a non-cacheable OpenAI model list for the trusted tenant and subject. Discovery MUST use the current grants and chat eligibility without dispatching a request or advancing the routing cursor.

#### Scenario: Authorized list

- **WHEN** the caller has a verified tenant and subject
- **THEN** return sorted logical aliases with an eligible chat target. Omit target IDs, provider model names, credentials and other tenants’ aliases.

#### Scenario: No eligible target

- **WHEN** the verified caller has no currently usable alias
- **THEN** return an empty data array.

#### Scenario: Missing identity

- **WHEN** the tenant or subject is missing
- **THEN** deny access before returning any model information.

#### Scenario: Existing selectors

- **WHEN** the option is absent or disabled
- **THEN** preserve the existing request path.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9493#issuecomment-8143360932
