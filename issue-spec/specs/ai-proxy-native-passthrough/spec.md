# ai-proxy-native-passthrough

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8783

## Requirements

### Requirement: Forward native AI traffic using the caller credential and preserve vendor errors

An explicitly selected native request uses its original wire content and caller credential at the configured endpoint. The gateway MUST preserve the original vendor result unless a bounded, eligible same-endpoint 429 replay can actually start.

#### Scenario: Native wire and status

- **WHEN** A native request is routed with an explicit endpoint and optional stripPrefix
- **THEN** Forward the method, raw remaining path and query, end-to-end headers and body, and stream the vendor status and body including SSE.

#### Scenario: Retry budget

- **WHEN** The upstream returns 429 and its error body or retry delay exhausts the deadline
- **THEN** Return the original vendor 429 with its headers and body, with no second dispatch.

#### Scenario: Converted configuration and conflicts

- **WHEN** A converted selector is updated or a native selector overlaps body-changing behavior
- **THEN** Preserve the converted credential contract, reject invalid native configuration and fail closed for an active conflict before dispatch.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8783#issuecomment-7281567032
