<!-- issue-spec:type=SPEC id=SPEC-8862001 version=1 -->
# shared-divide-request-budget

Implementation task: [TASK-8870001](https://github.com/apache/shenyu/issues/8871).

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8862

## Requirements

### Requirement: Shared time budget for opted-in ordinary Divide requests

For a configured original ordinary HTTP path the gateway MUST arm a monotonic deadline before worker scheduling, share the deadline across reactive plugin waits, acquisition, retries and ordinary response writing, and cancel subscribed work at expiry. Exact path membership and a finite budget are set by the operator. Zero or absent configuration disables the budget.

#### Scenario: Time already spent before matching

- **WHEN** the only worker stays busy or a reactive front plugin remains pending beyond the budget
- **THEN** the gateway returns 504 without waiting for the worker or plugin, cancels queued or subscribed work, and never opens an upstream call for the expired request.

#### Scenario: Earlier component deadline

- **WHEN** an enabled HTTPRoute or transport timeout expires while shared time remains
- **THEN** that component retains its timeout and the shared-expiry counter is not incremented.

#### Scenario: Supported streaming media

- **WHEN** the forwarded final upstream headers identify SSE or NDJSON within the shared budget
- **THEN** the shared timer is released for the stream body and independent component limits still apply.

#### Scenario: Committed write and cancellation

- **WHEN** the shared budget expires during a committed ordinary response
- **THEN** the original upstream subscription and response write end without writing another error response; the shared expiry is observable once.

#### Scenario: Opted-in response ownership without an HTTPRoute timeout

- **WHEN** an opted-in ordinary request receives upstream headers without a separate HTTPRoute timeout
- **THEN** Netty uses the response-header path that can restore gateway headers before commitment, and the HTTP client owns cleanup of the accepted upstream response until it completes or is cancelled.
- **AND** cancellation or shared expiry releases the upstream response so another request can use the pool.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8862#issuecomment-7377203109
