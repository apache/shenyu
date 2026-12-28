# ai-proxy-remaining-budget

## Purpose

Define the behavior contract for the remaining budget that the shared AI
observability contracts expose: how much of the effective request budget was
left at the moment an admission decision was made.

This capability continues the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified after `ai-proxy-budget-facts`, which established the
effective request budget the execution ran under. The field here is observed at a
different moment and belongs to a different owner: it is the budget that was
left when a decision admitted an attempt, not the budget the request was
admitted against.

The deadline ownership of #8121 / #7931 is reused rather than a second deadline
introduced. The shared contracts only record what the deadline owner decided;
they add no budget policy and change no attempt decision.

The specification retains audit schema version 2 while adding optional fields,
for the same reason as in `ai-proxy-retry-count` and `ai-proxy-budget-facts`: the
version is shared by AI and MCP terminal records, so a version bump would also
affect MCP records. Audit records are backward compatible, and a consumer that
does not know a field does not read it, so the version is deliberately left
unchanged.

Related AI Proxy orchestration and extension contract planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465008`
- TASK: `TASK-8466008`

Those artifacts define the orchestration contract: how a request is planned, how
attempts execute and how retry, fallback and commitment behave. They do not
cover the budget facts.

## Requirements

### Requirement: Report the remaining budget at each admission decision

The remaining budget MUST be the budget that was left at the moment the
admission decision was made that admitted the attempt.

The value belongs to the attempt that the decision admits. It MUST be consumed
by the attempt that follows the decision, and MUST NOT be carried over to a
later attempt. An attempt that starts without a new decision therefore reports
no remaining budget rather than inheriting a consumed one.

The deadline owner decides what the remaining budget was at that moment. The
shared contracts only record it.

Every execution path that admits an attempt MUST publish the remaining budget
it observed at that admission decision. This covers the coordinated path, where
the primary attempt, a retry and a fallback are all admitted, and the native
passthrough path, which owns its own deadline and admits its attempts,
including the attempts of its own retry. A path that admits an attempt and
publishes no remaining budget would leave the attempt and the logical record
without the fact this capability exists to report.

Each path measures its own deadline with its own monotonic clock, so the
remaining budget a path reports is the one its own deadline observed. The
contract does not require the paths to share a clock, only that each publishes
what it observed.

### Requirement: The attempt reports the budget it was admitted against

An attempt MUST report the remaining budget observed at the decision that
admitted it.

The attempt may have failed, been cancelled or never received a byte, but the
admission already happened, so the attempt still reports the budget it was
admitted against. A failure does not erase the budget the attempt was admitted
against.

### Requirement: The logical request reports the budget of the most recent decision

The logical request MUST report the remaining budget observed at the most recent
admission decision of the request.

Reporting the most recent decision on the logical record means a consumer reads
one remaining budget for the request instead of correlating it across the
attempt records. The attempt records keep the remaining budget each of them
was admitted against, so the two views are consistent rather than conflicting.

### Requirement: A remaining budget reports at least one millisecond while it is alive

The remaining budget MUST be reported in milliseconds. A deadline that has not
passed MUST NOT be reported as a remaining budget of zero, because zero means
the deadline had already passed. A deadline that is still alive but has less
than a millisecond left MUST be reported as one millisecond.

The conversion from the deadline's precision to milliseconds truncates, the
same way the effective request budget converts its own duration, so a
remaining budget never reports more than the deadline actually has left. The
single exception is a deadline that is alive but has less than a millisecond
left, which is reported as one millisecond rather than as zero, because zero
would claim that the deadline had passed.

A remaining budget of zero is the encoding of a deadline that had passed at the
moment it was observed, and it is a distinct value from an absent remaining
budget. A caller that observes a passed deadline and publishes that observation
reports zero.

This does not mean that a request whose deadline has passed produces a
remaining budget of zero. The paths that refuse a request whose deadline has
passed refuse it before any admission decision is made, so they publish no
admission value and start no attempt, and the request reports no remaining
budget at all. Zero is what a caller publishes when it observes and publishes a
passed deadline, not what a refusing path produces.

### Requirement: Unknown values stay absent

The shared contracts MUST leave a remaining budget absent when it was not
observed. A missing remaining budget MUST NOT be reported as a zero, and the
audit sink MUST omit the field from its output rather than printing a default.

A remaining budget of zero IS a real fact and MUST be reported, because it means
a deadline had passed and the caller published that observation. It is therefore
distinct from an unobserved remaining budget.

### Requirement: The budget never carries content

The budget facts MUST carry durations only. They MUST NOT carry a throwable
message, a credential, a request body, a response body or a header value.

## Scenarios

#### Scenario: A request that completes on its primary attempt

- **WHEN** a logical request completes on its primary attempt
- **THEN** the attempt reports the remaining budget observed at its admission decision
- **AND** the logical record reports the remaining budget of the most recent decision

#### Scenario: A request that retries

- **WHEN** a request retries and the retry is admitted against a new decision
- **THEN** the first attempt keeps the remaining budget it was admitted against
- **AND** the retry reports the remaining budget of the decision that admitted it
- **AND** the logical record reports the remaining budget of the most recent decision

#### Scenario: An attempt that fails after the admission

- **WHEN** an attempt fails after it was admitted
- **THEN** the attempt still reports the budget it was admitted against
- **AND** the failure does not remove the budget from the attempt record

#### Scenario: A request that the deadline prevents before any attempt is admitted

- **WHEN** the deadline expires before any attempt of the request is admitted
- **THEN** no attempt record is produced for that attempt
- **AND** the logical record reports no remaining budget, because no admission
  decision was made for an attempt that never started

#### Scenario: A later attempt that the deadline prevents

- **WHEN** an attempt of the request was already admitted and reported a remaining budget
- **AND** the deadline expires before a later attempt is admitted
- **THEN** the later attempt produces no attempt record and no admission decision
- **AND** the logical record keeps the remaining budget of the most recent decision that was actually made

#### Scenario: A native passthrough attempt

- **WHEN** the native passthrough path admits an attempt
- **THEN** the attempt reports the remaining budget the passthrough deadline
  observed at that admission decision
- **AND** the logical record reports the remaining budget of that decision

#### Scenario: A native passthrough attempt that retries

- **WHEN** the native passthrough path retries an attempt
- **THEN** each attempt reports the remaining budget of the decision that
  admitted it
- **AND** the earlier attempt does not inherit the budget of the later decision

#### Scenario: An attempt that starts without a new decision

- **WHEN** an attempt starts after a decision was already consumed by an earlier
  attempt
- **AND** no new decision was published
- **THEN** the attempt reports no remaining budget
- **AND** the attempt does not inherit the consumed remaining budget

#### Scenario: A budget that reached zero

- **WHEN** a caller observes a deadline that has passed and publishes that observation
- **THEN** the zero is reported as an observed remaining budget
- **AND** it is not treated as an absent value

#### Scenario: A deadline with less than a millisecond left

- **WHEN** the deadline is still alive but has less than a millisecond left
- **THEN** the remaining budget is reported as one millisecond
- **AND** it is not reported as zero, because zero means the deadline passed

## Out of scope

- The effective request budget the execution ran under, which is specified by
  `ai-proxy-budget-facts`
- The final status field, which reports the logical semantic outcome
- The attempt timing boundaries, which report the first byte and the first content output
- The configured per-attempt timeout, which stays separate from the overall budget
- Any metric label for these fields, which would need a bounded label dictionary
- A second deadline, which the AI Proxy does not need because #8121 already
  owns one
