# ai-prompt-versioned-publication

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8743

## Requirements

### Requirement: Author and freeze immutable tenant prompt versions

Admin MUST distinguish drafts, immutable scoped manifests and release history, enforce action and tenant authorization and validate bounded template variables, pinned dependencies, model compatibility, actors and canonical digests.

#### Scenario: Frozen content

- **WHEN** an authorized tenant editor freezes a validated draft
- **THEN** a unique immutable version records the manifest and digest; subsequent edits and releases cannot rewrite it

#### Scenario: Isolation and dependency validation

- **WHEN** authorization, input or a required dependency is missing or revoked
- **THEN** reject the operation before changing a version or release

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8743#issuecomment-7271714027

### Requirement: Gate tenant publication, canaries, promotion and rollback

A tenant release MUST use verified operator-owned evaluation evidence, deterministic canary allocation and transactional guarded transitions that preserve release history.

#### Scenario: Trusted offline gate

- **WHEN** a publisher starts a stable release or a canary
- **THEN** verify signed metrics and thresholds for the exact prompt, evaluation set, model/config and current policy

#### Scenario: Guarded promotion

- **WHEN** the scoped canary is active
- **THEN** promote only on sufficiently mature, sufficiently sampled passing online evidence for that generation

#### Scenario: Rollback and concurrent writes

- **WHEN** a publisher requests rollback or retries an operation
- **THEN** select only an authorized compatible previously published version; reject stale conflicting transitions and preserve idempotent outcomes

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8743#issuecomment-7271716934

### Requirement: Synchronize, render and observe the effective request version

Registry-bound requests MUST use one valid scoped snapshot for deterministic rendering, retry, fallback, terminal audit and authorized cache identity while preserving unbound behavior and protocol structures.

#### Scenario: Namespace synchronization

- **WHEN** a gateway connects or receives a release
- **THEN** atomically install complete newer scoped configuration and fail closed on missing usable bound data

#### Scenario: Cohorts and rendering

- **WHEN** authenticated subjects issue concurrent requests during rollout
- **THEN** select deterministically within their tenant, validate bounded variable types and preserve client messages and tool structures

#### Scenario: Pinned execution

- **WHEN** an admitted request streams, retries, falls back or looks up a cache entry
- **THEN** retain its effective version, validate the actual model and isolate authorized cache entries; record the effective identity without prompt or variable content

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8743#issuecomment-7271718587
