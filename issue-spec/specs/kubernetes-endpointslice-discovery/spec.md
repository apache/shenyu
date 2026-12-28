# kubernetes-endpointslice-discovery

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8793

## Requirements

### Requirement: Parse IPv6 upstream check addresses and isolate reused endpoints by optional instanceId

`UpstreamCheckUtils` MUST parse bracketed IPv6 (`[addr]:port` and `scheme://[addr]:port`) and reject malformed URLs safely without breaking IPv4/hostname parsing. `UpstreamIdentity`, `Upstream`, `UpstreamProps`, and `DivideUpstreamDataHandler` MUST support an optional nullable `instanceId` so endpoints sharing `(protocol, url, group, version)` with distinct `instanceId` values have distinct identities and `Upstream.buildSelectorKey(selectorId)` keys, while omitting or leaving `instanceId` blank preserves exact legacy identity and selector-key behavior.

#### Scenario: IPv6 upstream check URL parsing

- **WHEN** `UpstreamCheckUtils` parses `[fd00::1]:8080` or `http://[fd00::1]:8080`
- **THEN** host and port are extracted without splitting on interior IPv6 colons

#### Scenario: Reused IP:port with a new Pod instanceId

- **WHEN** a replacement Pod reuses `10.0.0.1:8080` with a different `instanceId` (`targetRef.uid`)
- **THEN** its `UpstreamIdentity` and `Upstream.buildSelectorKey(selectorId)` differ from the previous Pod incarnation, preventing inheritance of stale cache or circuit-breaker state while keeping sibling endpoints untouched

#### Scenario: Omitted or blank instanceId preserves legacy behavior

- **WHEN** `instanceId` is `null` or blank
- **THEN** `UpstreamIdentity` equality/hashCode and `Upstream.buildSelectorKey(selectorId)` are identical to existing non-Kubernetes behavior

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8793#issuecomment-7283599393
