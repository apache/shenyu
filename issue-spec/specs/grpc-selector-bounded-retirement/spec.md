# grpc-selector-bounded-retirement

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8978

## Requirements

### Requirement: Bounded retirement of gRPC selector clients

The gateway MUST stop admitting calls to a retired gRPC selector client immediately and let existing calls drain during its grace interval. The gateway MUST continue to count an owned channel until transport termination. The defaults are 30 seconds and two normal retirement slots. Missing or non-positive settings use these defaults. Expiry requests forced shutdown, with at most three attempts per retired channel.

#### Scenario: Bounded recovery with non-terminating channels

- **WHEN** the selector is at its normal retirement limit and at least one channel has exhausted forced shutdown attempts
- **THEN** the gateway admits at most one recovery client and still counts all un-terminated channels, with active plus retired channels bounded by N + 1 at a stable configured limit N

#### Scenario: Lowering the retirement limit

- **WHEN** the retirement limit is lowered while existing generations exceed the new allowance
- **THEN** new admissions follow the lower limit as those generations drain, while the registry continues to own and count them

#### Scenario: Deferred creation and deletion

- **WHEN** capacity becomes available for a deferred selector
- **THEN** the gateway retries creation automatically, retains the pending request until publication succeeds, and drops it if the selector is deleted

#### Scenario: Discovery refresh

- **WHEN** discovery refreshes an active selector's upstreams
- **THEN** the registry reuses the current client and its watcher receives the updated upstream addresses

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8978#issuecomment-7537593604
