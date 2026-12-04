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

This capability is covered by the AI Proxy orchestration and extension contract
planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465001`
- TASK: `TASK-8466001`

The retry count projects the retry facts that those artifacts already place
inside the AI Proxy attempt lifecycle onto the shared audit contract. It adds
no new attempt decision and no new retry policy.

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

- **WHEN** a scheduled retry is not started because the request was refused before the attempt
- **THEN** the retry is not counted
- **AND** no attempt record is produced for it

#### Scenario: An unobserved count stays absent

- **WHEN** a logical request carries no observed retry count
- **THEN** the audit record leaves the field absent
- **AND** the audit sink omits the field from its output rather than printing zero

#### Scenario: A request that never reached an attempt

- **WHEN** a request is refused before any upstream attempt starts
- **THEN** the retry count was never observed and the field stays absent
- **AND** it is NOT reported as zero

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
They depend on decisions that are still open, including the audit schema
version strategy and the provider-qualified target reference.
