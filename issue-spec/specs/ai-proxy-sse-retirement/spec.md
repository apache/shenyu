# ai-proxy-sse-retirement

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9515

## Requirements

### Requirement: Bound AI Proxy stream retirement after configuration changes

Gateways MAY opt in with `shenyu.plugins.ai.proxy.stream-retirement.enabled=true` (default false). With the policy enabled, AI Proxy MUST bound pending and streaming subscriptions per instance (`max-sessions`, default 1024) and use a single finite `grace` from the first ordinary replacement (default 30s, zero forces immediate expiry). Pending calls count until streaming eligibility is known. Converted non-streaming calls and native responses identified as non-SSE leave tracking. The existing attempt, transport and credential lifetimes still apply.

#### Scenario: Ordinary replacement

- **WHEN** a selector handle or accepted plugin defaults change while an eligible SSE stream is live
- **THEN** new admissions use the published configuration. Existing streams may finish on their original upstream within grace. Identical replay and rejected plugin defaults do not initiate retirement. Later reloads cannot extend grace.

#### Scenario: Explicit withdrawal

- **WHEN** a matched rule, selector or plugin is removed or disabled, or a proxy key is disabled or deleted
- **THEN** immediately cancel affected tracked subscriptions, including those in grace. A full proxy-key cache clear withdraws all tracked proxy-key admissions. Treat changes to routed grants conservatively and fail closed.

#### Scenario: Terminal signals

- **WHEN** a client disconnects, grace expires or a stream is revoked
- **THEN** propagate cancellation to the original upstream, release the subscription and leases, and never replay or report a clean completion on forced termination of committed output. Completion and errors also release tracking and timers.

#### Scenario: Capacity and configuration

- **WHEN** the tracking limit is reached or the operator supplies invalid settings
- **THEN** reject excess admissions with HTTP 503 before dispatch. Reject non-positive capacity and negative or unrepresentable grace at startup. Report retiring session count and nearest remaining grace without request or credential labels.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9515#issuecomment-8151997298
