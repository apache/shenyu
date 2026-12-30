# ai-proxy-local-refusal-facts

## Purpose

Define the behavior contract for a request the AI Proxy gateway refuses before it
contacts the upstream: what is checked, when the check runs, what status the
refusal reports, and what the refusal leaves behind.

This capability continues the request handling work tracked by
https://github.com/apache/shenyu/issues/8125 , which asks the AI Proxy attempt
lifecycle to report the attempts that actually started. It is specified after
`ai-proxy-orchestration-contracts`, which established how attempts are planned,
executed and committed.

The issue requires that the declared provider attempt population be the
population the reliability metrics measure. A request that the gateway refuses
locally never became a provider attempt, so it must not appear as one. This
capability makes that population exact by refusing a request the transport
cannot send before the attempt is registered.

Related AI Proxy orchestration and extension contract planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465006`
- TASK: `TASK-8466006`

Those artifacts define the orchestration contract: how a request is planned, how
attempts execute and how retry, fallback and commitment behave. They do not
cover the refusal of a request that cannot be sent. This capability adds the
refusal check to the transport boundary and the failure classification it needs,
and it changes no attempt decision and no retry policy.

## Requirements

### Requirement: Refuse unsendable requests before attempt registration

The AI Proxy transport MUST check whether a request can be sent BEFORE the
forwarding attempt is registered, and MUST refuse a request that cannot be
sent at that point.

The check MUST be part of the transport, because the transport alone knows the
destination, the method and the limits it applies. The check MUST have an
accepting default, so an existing transport that does not implement it keeps
its previous behavior.

A request MUST be refused when it declares no HTTP method at all, when its
destination is not absolute or declares no host, when its destination uses a
scheme the transport does not speak, or when its destination names a port the
transport cannot connect to.

A method that is present but that the upstream does not know MUST still be
sent, because the upstream answer to such a method is an upstream fact rather
than a local refusal.

**The refusal is reported as an outcome and reaches neither retry nor fallback**

A refusal MUST be reported to the caller as an attempt outcome rather than as an
error signal, so the retry classification never sees it.

The refusal MUST NOT leave an attempt record behind, MUST NOT be counted as a
started attempt, and MUST NOT reach the fallback decision. A transport that
reports a retryable failure kind MUST NOT be asked to send the same request
again after a refusal.

A request that the gateway refused locally MUST therefore be absent from the
provider attempt population the reliability metrics measure.

**The refusal status distinguishes a request from a destination**

A request the gateway could not build at all MUST be reported as an internal
server error, preserving the status for a missing method.

A refusal for an unusable method or destination MUST be reported as a bad
gateway.

A request that declares no HTTP method at all belongs to the first case. A
method that is present but unusable belongs to the second case, because the
method is part of the address the gateway had to send.

**The request size limit keeps its own status**

A request whose body exceeds the transport size limit MUST be refused with the
status the gateway already reported for a request that is too large, even when
the request is also unsendable.

The size check MUST run before the method and the destination checks, so the
order of the refusals does not change the reported status of a request that is
both too large and unsendable.

**A request without headers is sent**

An absent header map MUST be read as an empty one, and the request MUST be
sent. Headers are optional for an upstream request.


#### Scenario: A request with no method is refused before any attempt

- **WHEN** a provider builds a request that declares no HTTP method
- **THEN** the gateway refuses the request before the attempt is registered
- **AND** the refusal reports an internal server error
- **AND** no attempt record is produced
- **AND** the request is not counted as a started attempt

#### Scenario: A request with an unreachable destination is refused before any attempt

- **WHEN** a provider builds a request whose destination is not absolute, or
  declares no host, or uses a scheme the transport does not speak, or names a
  port outside the transport port range
- **THEN** the gateway refuses the request before the attempt is registered
- **AND** the refusal reports a bad gateway
- **AND** no attempt record is produced

#### Scenario: An unknown but well formed method is sent

- **WHEN** a provider builds a request that declares a method that is a valid
  HTTP token but that the upstream does not know
- **THEN** the gateway sends the request
- **AND** the upstream answer to that method is reported as an upstream fact

#### Scenario: A local refusal is not retried and does not reach the fallback

- **WHEN** a request is refused locally and a retry policy and a fallback are
  configured
- **THEN** the request is rejected by the transport precheck without a send
- **AND** the request is not counted as a started attempt
- **AND** no fallback attempt starts

#### Scenario: An oversized request keeps its own status

- **WHEN** a request body exceeds the transport size limit
- **THEN** the gateway refuses the request with the status it reports for a
  request that is too large
- **AND** the refusal happens before the attempt is registered

#### Scenario: A request without headers is sent

- **WHEN** a provider builds a request that carries no headers
- **THEN** the gateway sends the request

#### Scenario: A request that reached the upstream is unaffected

- **WHEN** a request reaches the upstream and does not retry
- **THEN** the request produces exactly one attempt record
- **AND** that attempt is the first attempt of the request
- **AND** that attempt reports the successful outcome

The attempt number of the audit record is the position of the attempt inside
its request, not a retry count. A separate capability reports how many
retries a request started, and this capability does not report it.

## Out of scope

- The upstream request content itself, which the provider builds through the
  public extension point and the gateway does not validate
- The protocol shape of the upstream answer, which stays a protocol failure
- The retry, fallback and budget semantics, which the orchestration contract
  already defines
- The retry count of a request, which the retry count capability reports; this
  capability reports only whether an attempt was started
- The attempt timing boundaries, which report the first byte and the first content output
- The fallback transition facts, which report where a request went and why

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8465#issuecomment-7648592277
