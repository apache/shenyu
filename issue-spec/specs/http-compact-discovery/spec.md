# http-compact-discovery

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8863

## Requirements

### Requirement: Negotiate HTTP Discovery representation on every fetch

An HTTP-sync Admin and gateway MUST preserve the full Discovery representation unless both endpoints opt in and the fetch advertises the supported version. Representation selection MUST preserve the source version and runtime behavior.

#### Scenario: Mixed capabilities in one namespace

- **WHEN** a full-only and a compact-capable gateway fetch the same Discovery revision from an opted-in Admin
- **THEN** only the capable recipient receives the compact runtime fields; both receive the same md5 and last modification time, and unrelated groups are unchanged.

#### Scenario: Compatibility and rollback

- **WHEN** either endpoint disables compact Discovery, the request advertises an unknown version, or the Admin only supports full snapshots
- **THEN** the gateway can refresh from the full representation.

#### Scenario: Mixed long polling and authoritative removal

- **WHEN** a large changed Discovery snapshot followed by an authoritative empty snapshot is applied
- **THEN** node identity, URL, weight and warmup time are preserved and the final snapshot removes obsolete routes.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8863#issuecomment-7377205079
