# ai-proxy-attempt-timing-boundaries

## Purpose

Define the behavior contract for the timing boundaries the shared AI attempt
lifecycle reports: when the upstream headers arrived and when the first upstream
body byte arrived, and when the response bytes were handed to the downstream
write path.

This capability continues the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified after `ai-proxy-retry-count`, which established that
a count the gateway did not observe stays absent rather than becoming a zero.

The issue requires that the first content the provider produces and the first
content the client can see be distinguished from the first headers and the
first bytes. It also states that a chunk or an SSE frame is not a token, so
time per token needs real token evidence.

This capability reports timings only. It changes no attempt decision, no retry
policy, no completion evidence and no usage measurement. A stream remains active
until it completes, fails or is cancelled, and this capability observes that
boundary rather than ending it.

The boundaries reach the shared audit records as well, because the audit
record is the fact source an operator reads. An attempt record carries the
attempt boundaries, and the logical record carries the downstream handover.

The first content boundary is deliberately excluded here. Whether provider
reasoning output counts as content is a semantic question that the shared
contract must settle first, and this capability would otherwise publish a
boundary whose meaning changes with the model.

This capability is covered by the AI Proxy orchestration and extension contract
planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465004`
- TASK: `TASK-8466004`

## Requirements

### Requirement: The attempt reports its timing boundaries

Each upstream attempt MUST report the elapsed time from the start of that
attempt to each timing boundary it observed: the upstream response headers and
the first upstream body byte.

The reported values MUST be elapsed milliseconds relative to the start of the
attempt, so that they share an origin with the attempt duration and can be
compared with it directly.

Each boundary MUST be reported at most once per attempt. A later boundary MUST
NOT overwrite an earlier observation.

### Requirement: The logical request reports the downstream handover boundary

The logical request MUST report the elapsed time from the start of the request
to the handover of response bytes to the downstream write path.

This boundary belongs to the logical request rather than to an attempt, because
a request hands its response to the downstream write path once, while it may
have made several upstream attempts.

The reported value MUST be elapsed milliseconds relative to the start of the
logical request, so that it shares an origin with the logical request duration.

The handover boundary MUST be reported at most once per logical request. A
later write into the same response path MUST NOT overwrite the earlier
observation, because it is not the handover of the response.

### Requirement: The boundaries are distinguishable

The upstream header boundary and the upstream first byte boundary MUST be
reported separately. The downstream handover boundary MUST be reported
separately from both, on the logical request rather than on an attempt.

The upstream first byte boundary MUST be measured on the raw upstream response
bytes. It MUST NOT be measured on converted or encoded output, because protocol
conversion happens between the upstream response and the downstream write.

The downstream handover boundary MUST be measured when the response bytes are
handed to the downstream write path. It MUST NOT be reported as the time the
client received the bytes, which the gateway cannot observe.

### Requirement: Unknown boundaries stay absent

A boundary that was not observed MUST be absent. A missing boundary MUST NOT be
reported as a zero, and MUST NOT be reported as a successful measurement.

A boundary is absent when the attempt failed before reaching it. An attempt
that fails before the upstream headers arrive MUST leave both of its own
boundaries absent, while still reporting its attempt duration. A logical
request that never handed a response to the downstream write path MUST leave
the downstream handover boundary absent.

### Requirement: The boundaries do not end the stream

Reporting a boundary MUST NOT complete the attempt, MUST NOT release the
upstream subscription, and MUST NOT change whether the response may still be
replayed. The stream remains active until it completes, fails or is cancelled.

### Requirement: No time per token is derived from frames

This capability MUST NOT report a time per token. A chunk, an SSE frame or a
delta is not a token, so a per-token duration derived from them would be a
fabricated measurement.

A time per token MAY only be derived from token evidence that the provider
reported, and any such value MUST state its formula and its source.

### Requirement: The boundaries carry no content

A reported boundary MUST NOT carry request content, response content, a
credential, a header value, a provider name or a model name. It is a duration,
and nothing else.

### Requirement: The boundaries reach the shared audit records

An attempt audit record MUST carry the timing boundaries observed during that
attempt. A logical audit record MUST carry the downstream handover boundary.

An attempt audit record MUST NOT carry the downstream handover boundary,
because the handover belongs to the logical request. A logical audit record
MUST NOT carry the attempt boundaries, because they belong to one attempt.

A boundary that was not observed MUST be absent from the audit record. It MUST
NOT be recorded as a zero.

## Scenarios

#### Scenario: A streaming attempt completes normally

- **WHEN** an upstream attempt receives response headers
- **AND** the upstream sends at least one body byte
- **THEN** the attempt reports the header boundary
- **AND** the attempt reports the upstream first byte boundary
- **AND** the upstream first byte boundary is not greater than the attempt
  duration

#### Scenario: An attempt fails before the response headers

- **WHEN** an upstream attempt fails while acquiring the connection
- **THEN** every boundary is absent
- **AND** the attempt still reports its duration

#### Scenario: An attempt fails after the headers but before any body byte

- **WHEN** an upstream attempt receives response headers
- **AND** the upstream fails before sending a body byte
- **THEN** the header boundary is reported
- **AND** the upstream first byte boundary is absent

#### Scenario: A non-streaming response is measured at both ends

- **WHEN** a non-streaming upstream response completes
- **THEN** the upstream first byte boundary is reported
- **AND** the logical request reports the downstream handover boundary
- **AND** the two are reported separately rather than as one value

#### Scenario: A downstream write fails after the handover

- **WHEN** the response bytes are handed to the downstream write path
- **AND** the write then fails
- **THEN** the logical request still reports the downstream handover boundary
- **AND** the request still reports the write failure

#### Scenario: A stream is cancelled mid-flight

- **WHEN** a client cancels an active stream
- **THEN** the boundaries observed before the cancellation are reported
- **AND** the boundaries after the cancellation are absent

#### Scenario: A protocol conversion sits between the boundaries

- **WHEN** an upstream response is converted into a different client protocol
- **THEN** the upstream first byte boundary is measured on the upstream bytes
- **AND** it is not measured on the converted bytes

#### Scenario: The boundaries reach the audit records

- **WHEN** an attempt observed the header boundary and the upstream first byte
  boundary
- **AND** the logical request handed its response to the downstream write path
- **THEN** the attempt audit record carries both attempt boundaries
- **AND** the attempt audit record does not carry the downstream handover
- **AND** the logical audit record carries the downstream handover
- **AND** the logical audit record does not carry the attempt boundaries

## Out of scope

- The first content boundary, which needs the provider-versus-client content
  definition settled before it can be specified
- Any time per token metric, which needs token evidence this capability does
  not produce
- The fallback facts, the budget fields and the final status field, which are
  separate capabilities
- Any metric label for these boundaries, which would need a bounded label
  dictionary

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8465#issuecomment-7648331211
