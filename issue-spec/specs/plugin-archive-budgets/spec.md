# plugin-archive-budgets

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9594

## Requirements

### Requirement: Bounded gateway runtime extension archive loading

The gateway MUST enforce positive finite limits for runtime extension archive input bytes, total ZIP entries, uncompressed bytes per ZIP entry, and total uncompressed entry bytes before exposing a parsed candidate. Default limits MUST be 16 MiB archive input, 10,000 entries, 16 MiB per entry, and 64 MiB total expanded bytes. The same configured limits MUST apply to filesystem and Admin-synchronized artifacts. Accounting MUST use bytes actually read, including metadata, manifests, resources, empty directories and duplicate names; unknown or stale ZIP size metadata MUST NOT bypass accounting. A rejection MUST return no partial candidate and MUST occur before replacement so an already active plugin remains usable. Positive finite values may be raised for larger trusted artifacts; zero or negative values MUST NOT disable limits. These budgets bound archive input/expanded payload only, not total heap or earlier sync transport/deserializer allocations.

#### Scenario: Accept an archive exactly within every configured limit

- **WHEN** a filesystem or Admin-synchronized artifact is valid and its input bytes, entry count, each expanded entry and total expanded bytes are equal to or below the configured positive limits
- **THEN** the gateway returns the complete parsed candidate and preserves existing class, resource, Maven metadata and module-descriptor handling

#### Scenario: Reject each archive budget overrun

- **WHEN** archive input, ZIP entry count, one entry's actual expanded bytes, or cumulative expanded bytes exceeds its configured limit by at least one unit
- **THEN** the gateway rejects the candidate with a bounded reason identifying the exceeded dimension and does not expose a partial candidate

#### Scenario: Count all archive entries and actual expanded content

- **WHEN** an archive contains directories, duplicate names, manifests, Maven metadata, highly compressible data, or entries with unavailable or inaccurate size metadata
- **THEN** every entry counts toward the entry limit and every byte actually read counts toward per-entry and total-expanded limits, regardless of whether a later map insertion replaces a duplicate name

#### Scenario: Reject oversized filesystem input while reading

- **WHEN** a filesystem archive exceeds the input budget, including when it grows during reading
- **THEN** the loader detects the first byte beyond the limit and rejects without reading the entire oversized file into an unbounded array

#### Scenario: Check synchronized encoded input before decode

- **WHEN** an Admin-synchronized Base64 archive's decoded length exceeds the configured input budget
- **THEN** the gateway rejects before allocating the decoded archive buffer and does not pass it to class loading

#### Scenario: Preserve active plugins after rejection

- **WHEN** a replacement archive exceeds any budget while a valid plugin generation is active
- **THEN** the active generation remains available, the rejected partial candidate is discarded, unrelated candidates and deleted paths continue to reconcile, and a later valid replacement can succeed

#### Scenario: Reject invalid or disabled limits

- **WHEN** any configured archive limit is zero, negative, or exceeds the supported finite integer capacity
- **THEN** configuration validation rejects the value rather than treating it as unlimited

#### Scenario: State the resource boundary accurately

- **WHEN** operators read the archive-limit configuration or migration guidance
- **THEN** the documented guarantee is limited to archive input and expanded payload and explicitly excludes total heap, temporary parser copies, and earlier data-sync transport/deserializer allocation

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9594#issuecomment-8222585250
