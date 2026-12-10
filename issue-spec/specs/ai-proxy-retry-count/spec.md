# ai-proxy-retry-count

## Purpose

Define the behavior contract for the started retry count that the shared AI
observability contracts expose.

This capability is the first of the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified on its own so that the counting semantics can be
agreed before the remaining operational fields — the fallback target
references, the fallback reason, the budget fields and the final status — are
specified.

The draft retains audit schema version 2 while adding an optional field. The
version is shared by AI and MCP terminal records, so a version bump would also
affect MCP records. Audit records are backward compatible, and a consumer that
does not know the field does not read it, so the version is deliberately left
unchanged.

Related AI Proxy orchestration and extension contract planning artifacts exist
and are background for this capability:

- Orchestration Proposal: https://github.com/apache/shenyu/issues/8465
- Orchestration Design: https://github.com/apache/shenyu/issues/8466
- Orchestration Implement: https://github.com/apache/shenyu/issues/8467

Those artifacts specify the orchestration contract: how a request is planned, how
attempts execute and how retry, fallback and commitment behave. They do not
identify this capability, and their own SPEC and TASK identifiers belong to
them rather than to the retry count. This capability adds the counting
semantics to the attempt lifecycle those artifacts describe, and it adds no
attempt decision and no retry policy of its own.

### This capability's own planning artifacts

The retry count is its own capability, so it carries its own Proposal, Design
and Implement issues and its own SPEC and TASK identifiers. Those identifiers
are not yet assigned: they are created on the planning issues for this
capability, and this section records them once they exist.

- Proposal issue: not yet assigned
- Design issue: not yet assigned
- Implement issue: not yet assigned
- SPEC identifier: not yet assigned
- TASK identifier: not yet assigned

## Requirements

### Requirement: The shared attempt lifecycle counts the retries that actually started

The shared AI attempt lifecycle MUST report, on the logical request, the number
of retries that actually started.

The count MUST be incremented when an attempt is accepted with the retry kind.
A retry that was decided but never became an attempt MUST NOT contribute,
including a retry blocked from replay and a retry cancelled during its
backoff. The primary attempt and the fallback attempt MUST NOT be counted as
retries.

The count MUST travel on the logical request facts. An attempt record describes
one attempt and MUST NOT carry a retry count. A governance observation is not
an execution result and MUST NOT carry a retry count either.

The count MUST distinguish "no retry started" from "not observed". A logical
request with no retry MUST report zero. A logical request whose retry count was
not observed MUST leave the field absent, and MUST NOT report zero in its place.

The count is observed once the gateway has registered an attempt. A request that
never reached that point has no observed count, so the field stays absent. A
request that was refused after the attempt was registered has an observed count,
and that count is a real zero rather than an absence.

#### Scenario: Primary, retries and one fallback

- **WHEN** a logical request performs a primary attempt, two retries and one fallback attempt
- **THEN** the retry count is two
- **AND** the primary attempt and the fallback attempt are not counted as retries
- **AND** the attempt records show four attempts in total
- **AND** the attempt records carry no retry count

#### Scenario: A retry that was decided but never started

- **WHEN** a logical request is cancelled while a scheduled retry is waiting in its backoff
- **THEN** the retry count is zero
- **AND** the logical outcome is a cancellation
- **AND** only the primary attempt is reported

#### Scenario: A suppressed retry never becomes an attempt

- **WHEN** a scheduled retry is not started because the request was refused before the retry
  could be registered
- **THEN** the retry is not counted
- **AND** no attempt record is produced for it

#### Scenario: An unobserved count stays absent

- **WHEN** a logical request carries no observed retry count
- **THEN** the audit record leaves the field absent
- **AND** the audit sink omits the field from its output rather than printing zero

#### Scenario: A request that never reached an attempt

- **WHEN** a request is refused before the gateway registers an attempt, for example because
  the request body cannot be planned into an upstream call
- **THEN** the retry count was never observed and the field stays absent
- **AND** it is NOT reported as zero

#### Scenario: A request refused after an attempt was registered

- **WHEN** a request is refused by the transport after the gateway registered an attempt
- **THEN** the attempt exists and the retry count was observed
- **AND** the count is zero, because no retry started on top of that attempt

#### Scenario: An executed request that did not retry

- **WHEN** a request started at least one attempt and never retried
- **THEN** the retry count is zero
- **AND** zero is a reported fact, distinct from an absent count

### Requirement: The audit record rejects a retry count it cannot own

The audit event builder MUST reject a retry count on a record that is not a
logical record, and MUST reject a negative retry count.

#### Scenario: An attempt or governance record with a retry count

- **WHEN** a retry count is supplied for an attempt record or a governance observation
- **THEN** the record is rejected

#### Scenario: A negative retry count

- **WHEN** a negative retry count is supplied for a logical record
- **THEN** the record is rejected

## Out of scope

The remaining operational fields of https://github.com/apache/shenyu/issues/8125
are not specified here: the fallback target references, the fallback reason, the
request budget fields, the final status, and the attempt timing boundaries.
They depend on decisions that are still open, including the provider-qualified
target reference.

The audit schema version strategy is not among them. This specification settles
the version for this capability: the version stays unchanged, as described above.

The local request precheck and the local refusal rules are not among them
either. A precheck refuses a request the gateway cannot send before it reaches
the upstream, and it changes the gateway's own outward behavior: which status
the gateway reports, whether the refusal is retried and whether the attempt is
registered at all. That behavior is a separate capability and is specified
separately, because it does not belong to a count. This specification only
observes the consequence of the attempt registration boundary for the count, so
that a count the gateway never observed stays absent.

## Source SPEC comments

- not yet assigned — the canonical SPEC comment for this capability is created
  on its own planning issue
