# read-only-base-configuration

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9118

## Requirements

### Requirement: Opt-in read-only publication of base gateway configuration

For a plugin that opts in through AbstractShenyuPlugin.useReadOnlyConfiguration(), the gateway MUST read plugin, selector and rule matching configuration from copies frozen at publication time, including current and previous condition lists and their elements, and MUST pass those frozen values to request execution. Published DTOs, nested lists and exposed map views MUST reject mutation. The derived match cache for opted-in plugins MUST store and return only frozen values and MUST NOT publish a result after its captured candidate lists are no longer the published lists. Legacy getters, backing maps and plugins that do not opt in MUST retain their existing mutable behavior, and direct writes through legacy maps MUST NOT become visible through the read-only contract. Intentionally live health, counter, inflight and parsed-handle state is outside this contract.

#### Scenario: Source mutation after publication

- **WHEN** a caller modifies a published DTO's synchronization source, its condition list or a condition element after publication
- **THEN** the previously published configuration and every reader holding it keep the values captured at publication time

#### Scenario: Rejected mutation of published data

- **WHEN** a consumer invokes any setter on a published DTO, mutates a published condition list, or writes through a published map, entry or value view
- **THEN** the write is rejected and the published configuration is unchanged

#### Scenario: Opt-in matching and legacy compatibility

- **WHEN** an opted-in plugin such as DividePlugin matches a request while a plugin that did not opt in matches the same kind of configuration
- **THEN** the opted-in plugin evaluates and receives frozen published DTOs, and the legacy plugin keeps its existing mutable path

#### Scenario: Derived match cache isolation

- **WHEN** an opted-in match is stored or read, or a caller attempts to store a mutable value in the published match cache
- **THEN** only frozen values are stored or returned, and a mutable value is rejected rather than copied on the request path

#### Scenario: Candidate changes and invalidation

- **WHEN** selector or rule candidate lists are republished or invalidated while a match is in flight
- **THEN** a result computed against the old candidate lists is not stored, normal invalidation removes both legacy and published entries including negative sentinels, and the next request matches the new candidates

#### Scenario: Legacy map isolation

- **WHEN** a caller writes directly to a legacy BaseDataCache or MatchDataCache backing map or mutates a legacy DTO
- **THEN** the adopted read-only view is unchanged, and only normal publication and invalidation APIs can change what opted-in plugins observe

#### Scenario: Request-owned overrides and live runtime state

- **WHEN** a request uses a generated default rule or the gateway updates upstream health, inflight and counter state
- **THEN** the request-local override does not mutate published configuration and live runtime state remains mutable

#### Scenario: DTO value and wire compatibility

- **WHEN** frozen DTOs are compared, hashed, serialized or deserialized
- **THEN** the frozen marker is absent from JSON, builders and deserialized objects remain mutable, and frozen and mutable equal-valued DTOs compare and hash symmetrically

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9118#issuecomment-7737556108
