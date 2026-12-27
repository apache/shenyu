# namespace-rewrite-configuration-revisions

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8804

## Requirements

### Requirement: Publish and activate immutable Rewrite configuration revisions

For a participating namespace and gateway, each subscribed legacy request MUST see one validated immutable Rewrite revision for matching and execution, until completion, failure or cancellation.

#### Scenario: Draft and assignment

- **WHEN** an operator changes both a selector and its rule in separate saves, then publishes and assigns the snapshot
- **THEN** the ordinary saves remain drafts. A committed candidate cannot activate on an unassigned gateway. New requests on the assigned instance switch together.

#### Scenario: Retention and subscription

- **WHEN** a request is paused across activation, or exits by success, error or cancellation
- **THEN** the old subscription retains its original matches and parsed handles. A subsequent subscription uses the newly assigned revision. Unused views are released and sustained reloads respect resource bounds.

#### Scenario: Candidate rejection

- **WHEN** out-of-order, duplicate, incomplete, invalid or corrupted revision data arrives, or preparation fails
- **THEN** a bad candidate cannot partially mutate the active view. Duplicates are idempotent. Without a valid first assignment the managed scope reports unavailable.

#### Scenario: Reconciliation and recovery

- **WHEN** a gateway reconnects, Admin restarts, the assigned set is empty or the operator rolls back
- **THEN** sync restores the persistent assigned snapshot including a deliberate empty one. Recovery publishes a higher validated revision using the chosen older content. It never rolls back live revocations.

#### Scenario: Scope and compatibility

- **WHEN** an unenrolled namespace or an incompatible channel or gateway is used
- **THEN** ordinary deployments keep the current behavior. Unsupported modes are identified explicitly and cannot receive or activate transactional drafts. Other live caches have no transactional guarantee.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8804#issuecomment-7303654659
