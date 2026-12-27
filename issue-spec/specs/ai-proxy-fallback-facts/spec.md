# ai-proxy-fallback-facts

## Purpose

Define the behavior contract for the fallback facts that the shared AI
observability contracts expose: the target the request came from, the target it
went to, and the classified reason the fallback happened.

This capability continues the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified after `ai-proxy-retry-count`, which established the
counting semantics for the started retry count. The three fields here describe
a fallback transition; they do not change any attempt decision or retry policy.

The issue requires the fallback facts to be trusted provider and model target
references for an **actual** transition, and to distinguish a proposed target
from a target that was actually used. It also requires the reason to be a
bounded classification, never throwable text, credentials or content.

The draft retains audit schema version 2 while adding optional fields, for the
same reason as in `ai-proxy-retry-count`: the version is shared by AI and MCP
terminal records, so a version bump would also affect MCP records. Audit
records are backward compatible, and a consumer that does not know a field
does not read it, so the version is deliberately left unchanged.

Related AI Proxy orchestration and extension contract planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465005`
- TASK: `TASK-8466005`

Those artifacts define the orchestration contract: how a request is planned, how
attempts execute and how retry, fallback and commitment behave. They do not
cover the fallback facts. This capability projects the fallback transition
those artifacts already place inside the AI Proxy attempt lifecycle onto the
shared audit contract, and it adds no attempt decision and no fallback policy
of its own.

## Requirements

### Requirement: Report facts of an actually started fallback transition

The shared AI attempt lifecycle MUST report, on the attempt that carries the
fallback kind, the trusted target the request came from, the trusted target it
went to, and the classified reason for the transition.

The reason MUST be one of a bounded set of values that classify the failure
that caused the fallback. It MUST NOT carry throwable text, exception
messages, credentials, request content or response content.

The facts MUST be reported on the attempt that was actually started as the
fallback. A fallback target that was configured or proposed but never started
MUST NOT be reported as a transition, and MUST NOT produce an attempt record.

### Requirement: The failed attempt reports no transition

The attempt that failed and caused the fallback MUST NOT report the transition.

The failed attempt is published before the fallback decision is made, so the
target the request went to was not known when that attempt ran, and reporting
the transition there would either invent a target or report a partial one. The
failed attempt therefore carries no fallback facts, and the attempt that
actually started the fallback carries the whole transition.

### Requirement: The logical request reports no transition

The logical request MUST NOT report the fallback transition.

The logical record describes the request as a whole rather than the upstream
exchange, and it carries the aggregate of the attempts that already include
the fallback attempt and its transition. A reader of the logical record learns
that the request succeeded, and a reader of the attempt records learns that a
fallback happened and why.

The logical request MUST therefore leave the fallback facts absent, also when
no fallback happened.

### Requirement: Unknown values stay absent

The shared contracts MUST leave a fallback fact absent when it was not
observed. A missing fact MUST NOT be reported as a zero, an empty string or a
placeholder, and the audit sink MUST omit the field from its output rather
than printing a default.

## Scenarios

#### Scenario: A fallback happens after an upstream status failure

- **WHEN** a primary attempt receives an upstream status that is eligible for fallback
- **AND** the fallback attempt starts
- **THEN** the fallback attempt reports the failed target as the fallback source
- **AND** the fallback attempt reports the fallback target as the fallback destination
- **AND** the fallback attempt reports the status classification as the reason
- **AND** the failed attempt reports no fallback facts, because it did not start the fallback
- **AND** the logical record leaves the fallback facts absent

#### Scenario: A fallback happens after a transport failure

- **WHEN** a primary attempt fails with a transport failure that is eligible for fallback
- **AND** the fallback attempt starts
- **THEN** the fallback reason is the transport classification
- **AND** the reason carries no exception message and no failure text

#### Scenario: A fallback happens after a credential failure

- **WHEN** a primary attempt fails with a credential failure that is eligible for fallback
- **AND** the fallback attempt starts
- **THEN** the fallback reason is the credential classification
- **AND** the reason carries no credential value

#### Scenario: A configured fallback that never starts

- **WHEN** a fallback target is configured
- **AND** the request completes on the primary attempt
- **THEN** no fallback attempt record is produced
- **AND** the logical record leaves the fallback facts absent

#### Scenario: A fallback that the deadline prevents

- **WHEN** a primary attempt fails
- **AND** the remaining budget does not allow the fallback
- **THEN** no fallback attempt is started
- **AND** the logical record leaves the fallback facts absent

#### Scenario: A request that never fell back

- **WHEN** a logical request completes on its primary attempt
- **THEN** the logical record leaves the fallback facts absent
- **AND** the audit sink omits the fields from its output

#### Scenario: The failed attempt carries no transition

- **WHEN** a primary attempt fails and a fallback attempt starts
- **THEN** the failed attempt record carries no fallback facts
- **AND** the fallback attempt record carries the whole transition

#### Scenario: The logical record carries no transition

- **WHEN** a request completed through a fallback attempt
- **THEN** the logical record carries no fallback facts
- **AND** the fallback attempt record carries the transition

#### Scenario: The target references carry no content

- **WHEN** a fallback transition is reported
- **THEN** the fallback source and destination carry the provider and the
  resolved model only
- **AND** they carry no request body, no response body, no credential and no
  header value

## Out of scope

- The budget fields, which reuse the #8121 / #7931 deadline ownership
- The final status field, which reports the logical semantic outcome
- The attempt timing boundaries, which report the first byte and the first content output
- Any metric label for these fields, which would need a bounded label dictionary

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8465#issuecomment-7648528087
