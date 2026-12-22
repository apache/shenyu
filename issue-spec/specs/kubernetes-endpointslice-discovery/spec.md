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

### Requirement: Scope Kubernetes Ingress selector upstream updates by owning backend Service and port

`IngressSelectorCache`, `DivideIngressParser`, `WebSocketParser`, `IngressReconciler`, and `EndpointsReconciler` MUST track per-selector owning `(serviceName, port)` metadata scoped per Ingress so an `Endpoints` update for one Kubernetes `Service` refreshes only selectors backed by that Service using each selector's recorded backend port. When a path rule falls back to `defaultBackend` upstreams, its recorded owning backend MUST stay aligned with `defaultBackend` and `IngressReconciler` MUST register `defaultBackend` Services for subsequent endpoint updates and delete cleanup. Existing `IngressSelectorCache` and `IngressConfiguration` method signatures and single-Service single-port Ingress behavior MUST remain backward-compatible.

#### Scenario: Multi-Service Ingress isolates selector updates

- **WHEN** an Ingress routes distinct paths to `service-a:8080` and `service-b:9090` and an `Endpoints` update arrives for `service-a`
- **THEN** only the selector backed by `service-a` has its upstreams updated, leaving the selector backed by `service-b` unchanged

#### Scenario: Same-Service multi-port Ingress preserves each selector's port

- **WHEN** an Ingress routes distinct paths to `service-a:8080` and `service-a:9090` and an `Endpoints` update arrives for `service-a`
- **THEN** each selector rebuilds its upstreams with its own recorded port (`8080` vs `9090`) rather than overwriting both with one Service-level port

#### Scenario: Default backend fallback keeps ownership and cleanup consistent

- **WHEN** a path rule's named Service has no endpoints and falls back to `defaultBackend` upstreams
- **THEN** the selector retains its primary path Service ownership alongside `defaultBackend` fallback ownership, `defaultBackend` endpoint updates refresh it while the path Service has no endpoints, arrival of the path Service's endpoints self-heals the selector back to the path Service, and subsequent `defaultBackend` updates do not overwrite healthy path Service upstreams

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8793#issuecomment-7283599393
- https://github.com/apache/shenyu/issues/8793#issuecomment-7959888864
