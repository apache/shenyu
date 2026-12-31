# grpc-retirement-diagnostics

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9522

## Requirements

### Requirement: Bounded gRPC client retirement evidence in gateway diagnostics

When gateway diagnostics are enabled, the existing bundle MUST expose a bounded, redacted resource-retirement section. Observations MUST preserve call admission, lease release, registry recovery, configuration authority and shutdown behavior.

#### Scenario: Published generations and pending requests

- **WHEN** client A retires with a live RPC and B is published for the same selector
- **THEN** report A as RETIRING and B as ACTIVE with different boot-local references and separate outstanding lease counts. A pending request, a failed factory or discovery reuse cannot create another published generation.

#### Scenario: Cancellation and grace

- **WHEN** cancellation precedes transport completion or the grace setting changes after retirement
- **THEN** count the lease until its existing terminal release. Derive age and remaining grace from monotonic elapsed time and the original grace, clamping remaining time at zero. Expiry alone cannot establish a shutdown attempt.

#### Scenario: Cleanup and late results

- **WHEN** graceful shutdown throws, forced attempts return or throw, or termination is observed during initialization or reaping
- **THEN** count exceptions by phase separately from attempts. Exhaustion, zero calls and return from shutdown cannot establish termination. Only observed channel termination yields TERMINATED. Freeze age at observation, distinguish pending results and apply late outcomes only to their original retained generation.

#### Scenario: Verifiable association

- **WHEN** the final ZIP contains the creating plugin instance and a unique selector with matching namespace, object reference, generation reference and creation-time handle digest
- **THEN** allow comparison within the same boot. Label the fields as observed at creation. A digest match cannot prove the same write, frozen discovery state, applied builder options or an Admin revision.

#### Scenario: Insufficient or conflicting evidence

- **WHEN** the selector changes, discovery arrives first, creation is deferred, an ID is reused, candidates collide or a section is clipped
- **THEN** never backfill from current values. Preserve known historical evidence and identify unavailable or conflicting comparisons. Suppress unsafe details and totals when context or namespace ownership is ambiguous. Never link solely by plugin name, ID or digest.

#### Scenario: Observability and restart

- **WHEN** a provider is absent, an observation is missing, a sample is repeated or delayed, sync reconnects or a context restarts
- **THEN** distinguish UNSUPPORTED, UNKNOWN, a successful empty sample and partial coverage. Scope ordering to boot and sample sequence. Keep live identities through reconnect. Reject stale updates and isolate previous boots.

#### Scenario: Bounds and isolation

- **WHEN** diagnostics are disabled, the registry is busy, observation storage fills, history expires or the bundle runs out of time or space
- **THEN** keep disabled mode free of diagnostic history. Do not wait for the registry lock, trigger cleanup or change admission. Bound live, pending and historical evidence, disclose loss and honor cancellation and final ZIP limits. New fields omit raw IDs, credentials, addresses, payloads and exception text. Disappearance alone cannot establish termination.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9522#issuecomment-8153068361
