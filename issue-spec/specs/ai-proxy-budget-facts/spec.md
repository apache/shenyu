# ai-proxy-budget-facts

## Purpose

Define the behavior contract for the effective request budget that the shared AI
observability contracts expose: the budget the request was admitted against,
which the execution ran under.

This capability continues the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified after `ai-proxy-retry-count` and
`ai-proxy-fallback-facts`, which established the counting semantics for the
started retry count and the facts of a fallback transition. The field here
describes the time budget the request was admitted against; it does not change
any attempt decision or retry policy.

The issue requires the initial budget to be the effective gateway request
budget that is never reset for an attempt. It also requires the deadline
ownership of #8121 / #7931 to be reused rather than a second deadline
introduced.

The remaining budget that was left at each scheduling or admission decision is a
separate fact, observed at a different moment and owned by the attempt that the
decision admits. It is specified by `ai-proxy-remaining-budget`, which builds on
this contract. This document covers the effective budget only.

The draft retains audit schema version 2 while adding optional fields, for the
same reason as in `ai-proxy-retry-count`: the version is shared by AI and MCP
terminal records, so a version bump would also affect MCP records. Audit
records are backward compatible, and a consumer that does not know a field does
not read it, so the version is deliberately left unchanged.

Related AI Proxy orchestration and extension contract planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465007`
- TASK: `TASK-8466007`

Those artifacts define the orchestration contract: how a request is planned, how
attempts execute and how retry, fallback and commitment behave. They do not
cover the budget facts. This capability projects the deadline the AI Proxy
already owns onto the shared audit contract, and it adds no attempt decision
and no budget policy of its own.

## Requirements

### Requirement: Report the effective request budget

The shared AI observability contracts MUST report, on every record that
describes an execution, the effective request budget the execution ran under,
in milliseconds.

The budget belongs to the logical request. It MUST be published once, when the
layer that owns the deadline establishes it, and MUST NOT be reset when an
attempt starts. A later publication MUST NOT narrow a budget that an already
running attempt was admitted against.

### Requirement: The attempt reports the budget it was admitted against

An attempt MUST report the effective request budget the execution ran under.

The attempt failed, was cancelled or never received a byte, the admission
already happened, so the attempt still reports the budget it was admitted
against. A failure does not erase the budget the attempt was admitted against.

### Requirement: The logical request reports the budget it ran under

The logical request MUST report the effective request budget the request ran
under.

The logical record and the attempt records carry the same effective budget, so
a consumer reads one budget for the request without correlating it across the
attempt records.

### Requirement: Unknown values stay absent

The shared contracts MUST leave a budget fact absent when it was not observed.
A missing budget MUST NOT be reported as a zero, and the audit sink MUST omit
the field from its output rather than printing a default.

### Requirement: The budget never carries content

The budget facts MUST carry durations only. They MUST NOT carry a throwable
message, a credential, a request body, a response body or a header value.

## Scenarios

#### Scenario: A request that completes on its primary attempt

- **WHEN** a logical request completes on its primary attempt
- **THEN** the attempt reports the effective request budget
- **AND** the logical record reports the effective request budget

#### Scenario: An attempt that fails after the admission

- **WHEN** an attempt fails after it was admitted
- **THEN** the attempt still reports the budget it was admitted against
- **AND** the failure does not remove the budget from the attempt record

#### Scenario: A request that the deadline prevents

- **WHEN** the deadline expires before an attempt starts
- **THEN** no attempt record is produced for that attempt
- **AND** the logical record reports the effective request budget

#### Scenario: A request that no layer gave a budget

- **WHEN** a request runs without a layer publishing an effective request budget
- **THEN** the attempt records report no budget facts
- **AND** the logical record reports no budget facts
- **AND** the audit sink omits the budget fields from its output

#### Scenario: A budget that is published twice

- **WHEN** the effective request budget is published and later published again
  with a smaller value
- **THEN** the first publication wins
- **AND** the reports keep the first effective budget

## Out of scope

- The remaining budget observed at each admission decision, which is specified
  by `ai-proxy-remaining-budget`
- The final status field, which reports the logical semantic outcome
- The attempt timing boundaries, which report the first byte and the first content output
- The configured per-attempt timeout, which stays separate from the overall budget
- Any metric label for these fields, which would need a bounded label dictionary
- A second deadline, which the AI Proxy does not need because #8121 already
  owns one
