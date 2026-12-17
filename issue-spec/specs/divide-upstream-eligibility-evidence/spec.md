# divide-upstream-eligibility-evidence

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8740

## Requirements

### Requirement: Explain local Divide upstream eligibility without changing admission

An enabled gateway diagnostic bundle MUST report separate, bounded observations of applied Divide membership, local healthy-pool membership, and local breaker admission for sampled endpoints. Collection MUST be read-only, isolate selectors, suppress raw identifying and secret material, and distinguish incomplete evidence from a confirmed exclusion.

#### Scenario: Ready member with open breaker

- **WHEN** a synced ready endpoint belongs to the local healthy pool and its breaker excludes ordinary traffic
- **THEN** report both observations and the recovery phase without consuming the recovery permit

#### Scenario: Admission changes and deletion

- **WHEN** a synced endpoint starts draining, becomes unready, or is removed
- **THEN** report its latest applied admission flags or remove its sampled record after deletion

#### Scenario: Incomplete or ambiguous evidence

- **WHEN** a snapshot or its scope cannot be joined reliably
- **THEN** report unknown evidence and omit identifiers that could expose a different scope

#### Scenario: Bounded sample

- **WHEN** the sample or scan is incomplete, the deadline expires, or the output reaches the byte limit
- **THEN** indicate partial coverage and keep collection and output bounded

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8740#issuecomment-7270574143
