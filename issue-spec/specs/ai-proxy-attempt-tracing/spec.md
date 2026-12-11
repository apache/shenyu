# ai-proxy-attempt-tracing

## Purpose

Define the behavior contract for the optional trace span that represents one
upstream attempt of the AI Proxy.

The AI Proxy does not depend on a tracing implementation. A deployment that
traces the gateway supplies a tracer; the AI Proxy then asks it for the span of
each attempt it actually starts. A deployment without tracing supplies nothing,
and the AI Proxy creates no span at all, so its behavior is unchanged.

This capability continues the operational work requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
the integration of the AI Proxy attempt lifecycle with the shared usage,
invocation and metrics telemetry. The issue requires that the trace of an
upstream call be distinguishable from the trace of the gateway request that
caused it.

This capability reports a span only. It changes no attempt decision, no retry
policy, no completion evidence, no usage measurement and no audit record. The
span is derived from facts that the shared observation already reports.

This capability is covered by the AI Proxy orchestration and extension contract
planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465001`
- TASK: `TASK-8466001`

## Requirements

### Requirement: The AI Proxy does not depend on a tracing implementation

The AI Proxy MUST NOT require a tracing implementation on its classpath. A
deployment that does not trace the gateway MUST observe exactly the behavior it
observed before this capability existed, including no span, no attribute and no
cost beyond one guard.

The attempt tracer MUST be an extension point that the AI Proxy module owns and
that a tracing implementation adapts to, so that the plugin module keeps no
dependency on a tracing SDK, exporter or tracer type.

### Requirement: One span per actually started attempt

The AI Proxy MUST create at most one span per upstream attempt that it
actually started. An attempt that was never started MUST NOT create a span.

An attempt that was started and then failed MUST still have a span, so that a
failed upstream call is visible in the trace.

A retry MUST create its own span, so that one request that retried produces
several spans, each with its own attempt number.

### Requirement: The span represents the whole upstream exchange

The span MUST start when the attempt starts, that is, when the upstream request
is handed to the transport.

The span MUST end when the upstream body was consumed, completed, failed or
was cancelled. It MUST NOT end when the upstream response headers arrived,
because the body is part of the upstream exchange and a span that ended at the
headers would hide the body duration.

A cancelled attempt MUST end its span. The span of a cancelled attempt MUST
carry the cancelled outcome, and MUST NOT be reported as a successful attempt.

The span and the shared attempt record therefore end at the same point, and a
span that ended earlier than its attempt record would be a contradiction.

### Requirement: The span is a child of the gateway server span

The span MUST be a child of the gateway server span of the request that caused
the attempt, taken from the explicitly propagated trace context. It MUST NOT
start a new trace.

Only the parent span identity MUST be carried over. Baggage and unrelated
application data MUST NOT reach the attempt span.

When the deployment propagates no parent, the span MUST start from the root
context rather than fail.

### Requirement: The span carries bounded attempt facts

The span MUST carry the attempt number, the attempt kind, whether the attempt
was selected in streaming mode, the provider, the client protocol, the target
protocol, the requested model and the resolved model, when those were observed.

The span MUST carry the upstream status and the semantic outcome of the
attempt, when they were observed.

The client protocol and the target protocol MUST be reported separately, because
the client protocol is the accepted wire contract while the target protocol is
the provider-native contract after routing.

A value that the gateway did not observe MUST be absent. It MUST NOT be
reported as a placeholder, and a zero MUST NOT stand for a value that was never
observed.

### Requirement: The span carries no content and no identity

The span MUST NOT carry the request body, the prompt, the response content, a
credential, an api key, a session identifier, a subject or any other raw user
identifier.

The tenant MAY be carried, because a tenant is a trusted deployment scope that
the operator already sees, and it is not a user identity. The subject and the
api key identify a user or a credential, and they MUST stay out of the default
profile.

### Requirement: The span does not change the attempt

Creating a span MUST NOT change whether an attempt starts, what it requests,
how long it may take, whether it may be retried, whether its body may be
replayed or what the shared observation reports.

A tracing implementation that rejects an attribute MUST NOT fail the upstream
attempt. The attempt is the business request; the span is telemetry.

### Requirement: Ending the span is idempotent

Ending a span MUST end it exactly once. A second end of the same span MUST be
ignored rather than producing a second record.

### Requirement: The tracing implementation is opt-in

A tracing implementation for the AI Proxy MUST be enabled explicitly by the
deployment. It MUST NOT be enabled by the presence of a tracing library alone,
because a library on the classpath does not mean the deployment configured a
tracer.

When the tracing is enabled but the deployment supplies no tracer, the
startup MUST fail with a clear error rather than silently producing no spans.

## Scenarios

#### Scenario: An attempt succeeds

- **WHEN** an upstream attempt receives a response and its body is consumed
- **THEN** one span is created for that attempt
- **AND** the span ends after the body was consumed
- **AND** the span carries the upstream status and the success outcome

#### Scenario: A response arrives but the body is still being consumed

- **WHEN** an upstream attempt received the response headers
- **AND** the body has not been consumed yet
- **THEN** the span is still open
- **AND** the span does not report an outcome yet

#### Scenario: An attempt fails before any response

- **WHEN** an upstream attempt fails before a response was received
- **THEN** one span is created for that attempt
- **AND** the span ends with the error outcome
- **AND** the span carries no upstream status

#### Scenario: The upstream rejects the request

- **WHEN** an upstream attempt receives a status that classifies the attempt as rejected,
  rate limited or failed
- **THEN** the span ends with that same outcome
- **AND** the span is not reported as a successful attempt
- **AND** the span carries the upstream status

#### Scenario: An attempt is cancelled

- **WHEN** a client cancels an attempt whose body was still being consumed
- **THEN** the span ends with the cancelled outcome
- **AND** the span is not reported as a successful attempt

#### Scenario: A request retries

- **WHEN** one request started a primary attempt and then a retry
- **THEN** each attempt has its own span
- **AND** each span carries its own attempt number

#### Scenario: An attempt that was never started

- **WHEN** the gateway refused an attempt before it started
- **THEN** no span is created for it

#### Scenario: The deployment traces the gateway

- **WHEN** an attempt runs while the deployment propagates a gateway server span
- **THEN** the attempt span is a child of that server span
- **AND** the attempt span shares its trace

#### Scenario: The deployment propagates no parent

- **WHEN** an attempt runs while no parent span was propagated
- **THEN** the attempt span starts from the root context
- **AND** the attempt still runs

#### Scenario: An invalid parent context

- **WHEN** an attempt runs while the propagated parent context is not a trace context
- **THEN** the attempt span starts from the root context
- **AND** the attempt still runs

#### Scenario: An attempt that was not observed

- **WHEN** an attempt received no response
- **THEN** the span carries no upstream status
- **AND** the span reports no placeholder for the absent status

#### Scenario: A deployment without tracing

- **WHEN** no tracer was supplied
- **THEN** no span is created
- **AND** the attempt behaves exactly as it did before this capability existed

#### Scenario: A subject and an api key are present

- **WHEN** an attempt runs for a request that carries a subject and an api key
- **THEN** the span carries neither of them
- **AND** the span carries no credential and no request content

#### Scenario: A tenant is present

- **WHEN** an attempt runs for a request that carries a tenant
- **THEN** the span carries the tenant

#### Scenario: The tracing implementation rejects an attribute

- **WHEN** the tracing implementation refuses one of the attempt attributes
- **THEN** the upstream attempt still runs
- **AND** the attempt still reports the same facts to the shared observation

#### Scenario: The span is ended twice

- **WHEN** the span of an attempt is ended more than once
- **THEN** only one span record is produced

#### Scenario: The tracing is enabled without a tracer

- **WHEN** the tracing is enabled and the deployment supplies no tracer
- **THEN** the startup fails with an error that names the missing tracer
