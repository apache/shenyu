# ai-evaluation-samples

## Purpose

Define the behavior contract for the optional evaluation samples the AI Proxy
exports and for the feedback joins that are authorized against them.

An operator who wants to evaluate an LLM workload routed through the gateway
has no sanctioned way to obtain evaluation data. The AI Proxy already reports a
body-free terminal observation for every call, but nothing turns that
observation into a versioned sample an offline evaluation runner can consume,
and nothing lets a judge's score rejoin the request it belongs to.

Collecting the request body implicitly, extending the lifetime of a response or
keeping unbounded join state would each be a new exposure. This capability
therefore stays metadata-only, opts in twice and stays bounded. With either
opt-in layer off, the gateway holds no evaluation state and behaves exactly as
it did before this capability existed.

This capability continues the operational work requested by
https://github.com/apache/shenyu/issues/8256 , which is the task issue that
asks for an opt-in evaluation sample export and a feedback correlation. The
issue requires that the exported sample be usable by an offline runner without
the gateway ever collecting request content.

This capability is covered by the AI evaluation planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/9152
- Design: https://github.com/apache/shenyu/issues/9153
- Implement: https://github.com/apache/shenyu/issues/9154
- SPEC: `SPEC-9152001`
- TASK: `TASK-9154001`

## Requirements

### Requirement: The capability is opt-in twice

The capability MUST be enabled explicitly at the gateway and on the route. A
gateway-wide property and a per-route evaluation block MUST both be required
before the gateway holds any evaluation state.

When either layer is off, the gateway MUST hold no evaluation state, MUST
export no sample and MUST observe exactly the behavior it observed before this
capability existed.

The manager and the exporter MUST exist only while the capability is enabled,
so that a deployment that does not use it carries no additional bean and no
additional state.

### Requirement: One sample per sampled terminal event

The gateway MUST export at most one sample per terminal AI call, and only for
the calls the configured sampling rate selects.

A sampling rate MUST be a probability in the range zero to one. A rate of zero
MUST sample nothing, and a rate of one MUST sample every terminal event.

A change of the configured rate MUST take effect without a gateway restart,
because the sampler for that route is rebuilt when the rate changes.

A rate outside the range zero to one MUST leave the route unsampled, MUST be
reported once for that route, and MUST NOT fail a request. The request path
MUST NOT throw for a rejected rate.

### Requirement: The evaluation manager and the application observer compose

The evaluation manager MUST NOT be registered as an application observer on
its own. The starter MUST compose it with the single optional application
observer explicitly.

One terminal event MUST produce exactly one sample when both are present, and
the application observer MUST still receive its event exactly once. No other
observer consumer MUST collect the evaluation manager accidentally.

### Requirement: The sample carries no content

The exported record MUST be metadata-only by construction. It MAY carry the
opaque gateway-minted sample id, the request, selector and rule ids, the
configuration generation, the terminal outcome, the status, the duration, the
attempt count and the provider-reported usage figures with their quality
status.

The record MUST NOT carry the request body, the response body, the prompt, the
model or policy version, a credential, an api key or any raw user identifier.

A trusted identity field MUST appear only when the route allow-lists it. The
recorded tenant MUST stay inside the join registry when it is not allow-listed,
because the tenant is the authority of a feedback join.

### Requirement: Unknown usage stays unknown

A usage figure that the provider did not report MUST be exported as absent.
It MUST NOT be exported as a zero and MUST NOT be exported as an invented or
estimated value.

### Requirement: The export path stays off the request path

Offering a sample to the exporter MUST be O(1) on the request path: a cached
route lookup, a sampler check and a bounded-queue offer whose overflow drops
and counts the record instead of blocking.

The record MUST be queued as an immutable value, and the JSON serialization
MUST happen on the exporter thread, so that a failing serializer is a counted
drop rather than a per-request cost.

A failing export sink MUST drop the batch and be counted as a drop. It MUST
NOT terminate the exporter and MUST NOT fail the request.

### Requirement: The export lifecycle is bounded and closes in order

The exporter MUST keep the admission queue, the join registry and the retained
feedback bounded by a configured capacity.

Closing the exporter MUST stop the admission, join the worker thread, drain
the remaining records and close the sink, in that order. A record offered
after the close MUST be counted as dropped instead of being queued forever.

### Requirement: The feedback join is authorized by the gateway

A feedback join MUST be authorized by the opaque sample reference that the
gateway minted together with the tenant that the gateway recorded. A request
identifier MUST NOT authorize a join.

An unknown, forged or expired reference MUST be rejected without creating
join state. A tenant mismatch MUST be rejected, and a malformed label set MUST
be rejected. A repeated judge id MUST update its labels idempotently, and
distinct judges MUST append up to the bounded per-sample budget.

The join surface of this first delivery is an embedded application API. There
is no HTTP endpoint, and an authenticated endpoint that takes the tenant from
the request's trusted context rather than from the body is a declared
follow-up.

### Requirement: The capability has no side effects on the traffic

The gateway MUST make no additional upstream call and no additional model call
because of this capability.

The gateway MUST retain no exchange and no request object. Every retained
value MUST be bounded by the configured capacity.

## Scenarios

#### Scenario: Neither opt-in layer is enabled

- **WHEN** the gateway-wide evaluation property is off, or the route carries no
  enabled evaluation block
- **THEN** the gateway holds no evaluation state
- **AND** it exports no sample
- **AND** it behaves exactly as it did before this capability existed

#### Scenario: The sampling rate samples a fraction of the traffic

- **WHEN** a route configures a sample rate of one percent
- **THEN** approximately one in a hundred terminal events produces a sample
- **AND** a rate of zero produces no sample at all

#### Scenario: The configured rate changes

- **WHEN** the operator changes the configured sample rate of a route
- **THEN** the new rate takes effect without a gateway restart
- **AND** the sampler is rebuilt for that route

#### Scenario: The configured rate is invalid

- **WHEN** a route configures a sample rate outside the range zero to one
- **THEN** the route stays unsampled
- **AND** the rejected value is reported once for that route
- **AND** the request path never throws

#### Scenario: One terminal event, one sample

- **WHEN** an application observer and the evaluation manager are both present
- **THEN** one terminal event produces exactly one sample
- **AND** the application observer still receives its event exactly once

#### Scenario: The exported sample carries no content

- **WHEN** a sample is exported
- **THEN** it carries no request content, no response content, no prompt, no
  model or policy version and no credential
- **AND** a trusted identity field appears only when the route allow-lists it

#### Scenario: The provider reported no usage

- **WHEN** the provider reported no usage figure for the call
- **THEN** the exported usage field is absent
- **AND** it is not a zero and not an invented value

#### Scenario: The export queue is full

- **WHEN** the bounded export queue is full when a sample is offered
- **THEN** the sample is dropped and counted as dropped
- **AND** the request path is not blocked and does not fail

#### Scenario: The serialization or the sink fails

- **WHEN** the sample cannot be serialized, or the export sink fails
- **THEN** the batch is dropped and counted as dropped
- **AND** the exporter keeps running

#### Scenario: The exporter is closed

- **WHEN** the exporter is closed
- **THEN** admission stops, the worker thread is joined, the remaining records
  are drained and the sink is closed in that order
- **AND** a record offered after the close is counted as dropped

#### Scenario: The feedback join presents an unusable reference

- **WHEN** a feedback join presents an unknown, forged or expired sample
  reference
- **THEN** the join is rejected
- **AND** no join state is created

#### Scenario: The feedback join presents the wrong tenant

- **WHEN** a feedback join presents a valid sample reference with a tenant that
  does not match the recorded tenant
- **THEN** the join is rejected as a tenant mismatch

#### Scenario: The feedback join presents malformed labels

- **WHEN** a feedback join presents a malformed label set
- **THEN** the join is rejected as invalid

#### Scenario: The same judge submits again

- **WHEN** the same judge id submits feedback for a sample again
- **THEN** its labels are updated idempotently
- **AND** distinct judges append up to the bounded per-sample budget

#### Scenario: The capability is enabled

- **WHEN** the evaluation capability is enabled
- **THEN** the gateway makes no additional upstream or model call
- **AND** it retains no exchange and no request object
- **AND** all retained state is bounded by the configured capacity
