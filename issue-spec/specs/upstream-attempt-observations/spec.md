# upstream-attempt-observations

## Purpose

Define the optional, read-only observation contract for individual upstream transport
attempts in the standard HTTP forwarding path. The contract describes facts an
observability consumer may read; it does not change routing, retry eligibility,
circuit-breaker policy or response-writing behavior.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8199
- https://github.com/apache/shenyu/issues/8209

## Requirements

### Requirement: One observation per admitted transport attempt

The adapter MUST create one observation for every transport subscription that is
admitted to the upstream client. A selection or validation rejection, a rejected
pool-group client, or an already expired request deadline MUST NOT be reported as an
upstream attempt. CURRENT retries and failover attempts MUST each receive an independent
identity; a later success MUST NOT overwrite an earlier attempt's facts.

#### Scenario: Local rejection before the transport call

- **WHEN** a request is rejected before an upstream transport call is subscribed, for example an expired request deadline or an unavailable pool group
- **THEN** no attempt observation is created, started or finished for that rejection

#### Scenario: Retry and failover attempts

- **WHEN** a transport attempt fails and a CURRENT retry or a failover to another target is subscribed
- **THEN** every subscription has its own attempt identity and exactly one terminal outcome, and the earlier attempt keeps its own ERROR or CANCELLED record

### Requirement: Read-only facts and bounded delivery

An observer MUST receive only the read-only view of an attempt. The adapter MUST own all
state writers, and an observer MUST NOT be able to change a recorded status or outcome.
Delivery MUST be ordered and bounded and MUST NOT run on the transport or Reactor
event-loop thread, so a slow, blocking or throwing observer cannot delay forwarding or
fail the request. With no observer registered the transport path MUST NOT allocate
observation objects.

#### Scenario: Slow or throwing observer

- **WHEN** a registered observer blocks or throws in a callback while a request is forwarded
- **THEN** the request still completes, and queued facts are bounded and delivered in order

### Requirement: Headers-ready is not response completion

Headers readiness MUST be recorded at each transport's response-header boundary, before a
retryable status is turned into a terminal error, and MUST be separate from the terminal
outcome. A rejected status drained without retries is an ERROR attempt, not a completed
one. The serving attempt finishes when its response body is done, failed or cancelled.
The observation MUST reuse the trace id of the gateway span and MUST NOT create another
span or trace context.

#### Scenario: Failover after a retryable status

- **WHEN** an attempt receives a retryable 503 and a failover attempt then succeeds with 200
- **THEN** the first observation carries status 503 and an ERROR outcome with its time to headers, and the second carries 200 and COMPLETED

#### Scenario: Gateway deadline

- **WHEN** an admitted attempt exceeds the gateway timeout before response headers arrive
- **THEN** its observation finishes exactly once as ERROR rather than being classified as a downstream cancellation
