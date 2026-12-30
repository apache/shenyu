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

The Ingress controller MUST record for every Divide and WebSocket selector the backend `(serviceName, port)` declared by its path as the primary backend and, when `spec.defaultBackend` declares a different Service or port, that backend as the fallback. A path without a Service backend MUST use `spec.defaultBackend` as its primary backend. An `Endpoints` or `Service` change MUST re-resolve only the selectors that reference that Service as primary or fallback. The controller MUST publish the primary addresses when there are any, otherwise the fallback addresses, otherwise an empty upstream set, and MUST NOT change the recorded primary backend while the fallback is in use. A declared port MUST be resolved through the Service port and matched to the endpoint port by protocol and Service port name; a declared number that is no Service port but equals an endpoint port MUST keep working, and any other undeclared port MUST resolve to no address. Existing `IngressSelectorCache` and three-argument `IngressConfiguration` signatures and single-Service single-port Ingress behavior MUST remain backward-compatible. WebSocket upstreams MUST be published with the `ws://` protocol; the controller does not read a protocol annotation for them.

#### Scenario: Multi-Service Ingress isolates selector updates

- **WHEN** an Ingress routes distinct paths to `service-a:8080` and `service-b:9090` and an `Endpoints` update arrives for `service-a`
- **THEN** only the selector backed by `service-a` has its upstreams updated, leaving the selector backed by `service-b` unchanged

#### Scenario: Same-Service multi-port Ingress preserves each selector's port

- **WHEN** an Ingress routes distinct paths to `service-a:8080` and `service-a:9090` and an `Endpoints` update arrives for `service-a`
- **THEN** each selector rebuilds its upstreams with its own recorded port (`8080` vs `9090`) rather than overwriting both with one Service-level port

#### Scenario: Default backend fallback keeps ownership and cleanup consistent

- **WHEN** a path rule's named Service has no endpoints and falls back to `defaultBackend` upstreams
- **THEN** the selector retains its primary path Service ownership alongside `defaultBackend` fallback ownership, `defaultBackend` endpoint updates refresh it while the path Service has no endpoints, arrival of the path Service's endpoints self-heals the selector back to the path Service, and subsequent `defaultBackend` updates do not overwrite healthy path Service upstreams

#### Scenario: Empty or deleted Endpoints clears upstreams when no fallback is available

- **WHEN** a selector's primary Endpoints become empty or are deleted and no fallback backend has addresses
- **THEN** the controller publishes an empty upstream set through `ShenyuCacheRepository#saveSelectorWithoutUpstreams`, clearing healthy pools, unhealthy pools, and circuit-breaker state

#### Scenario: Service-only port change triggers re-resolution

- **WHEN** only a `V1Service` port mapping changes without a new `V1Endpoints` event
- **THEN** the affected bound selectors are re-resolved against the updated Service port

#### Scenario: Undeclared port does not borrow another endpoint port

- **WHEN** an Ingress declares a backend port that matches neither a `ServicePort` nor a numeric container `EndpointPort`
- **THEN** the subset yields no address instead of falling back to the first TCP endpoint port

#### Scenario: Removing IngressClass cleans up like deletion

- **WHEN** an already-applied ShenYu Ingress changes its IngressClass away from `shenyu`
- **THEN** its selectors, rules, Service relations, TLS entries, and caches are removed using the same cleanup path as deletion

### Requirement: Decouple selector metadata from snapshot-diffed upstream publication

`ShenyuCacheRepository` MUST provide a structured publication entry `saveOrUpdateSelectorData(SelectorData, List<PublishedUpstream>)` carrying immutable `(url, protocol, weight)` upstreams separately from `SelectorData.handle`. Selectors published through this contract MUST store `handle = "[]"` and MUST be diffed per selector ID against the repository's last-published sorted upstream snapshot (order-insensitive, weight-aggregating per `(protocol, url)`, and weight-sensitive) rather than `UpstreamCacheManager`'s health view. Duplicate `(protocol, url)` entries MUST be merged by summing their weights with `int` saturation before diffing and publishing so cold-start and incremental updates produce identical effective weights. The structured publication path MUST serialize publish, delete, and invalidation per selector ID, MUST publish discovery upstreams before subscribing the selector, MUST write explicit `warmup = "0"` and `upstreamHost = ""` properties, and MUST NOT emit synthetic `status = 1` offline markers when endpoints scale down or clear. `saveSelectorWithoutUpstreams(SelectorData)` MUST delegate to this contract with an empty upstream list. Structured-management ownership MUST be tracked separately from snapshot validity: `deleteSelectorData` MUST clear both ownership and snapshot, while public `saveOrUpdateDiscoveryUpstreamData` and failed discovery writes MUST invalidate only the selector's stored snapshot so managed selectors remain protected against legacy single-argument saves until deleted; when a selector is absent from `BaseDataCache`, the repository MUST treat it as having no snapshot and publish both upstreams and selector. When a selector is managed by the structured publication contract, legacy single-argument `saveOrUpdateSelectorData(SelectorData)` MUST update only the selector metadata (normalizing its handle to `"[]"`) without modifying upstreams or the snapshot, while unmanaged selectors (such as Dubbo, gRPC, Request, Redirect, and unbound Ingress selectors) retain existing legacy behavior. Both `HTTPRouteReconciler` (for Divide selectors) and `IngressUpstreamPublisher` (for bound Divide and WebSocket selectors) MUST publish through this contract while preserving existing three-argument and five-argument `IngressConfiguration` constructors.

#### Scenario: Scale-down removes stale endpoints from both pools and circuit breaker without offline markers

- **WHEN** a selector published with `[A, B]` is republished with `[A]` through `saveOrUpdateSelectorData(SelectorData, List<PublishedUpstream>)`
- **THEN** only `A` is published with `status = 0` and `warmup = "0"` (no `status = 1` offline entry), `B` is removed from both healthy and unhealthy pools, `B`'s circuit-breaker state is evicted while `A`'s remains, and `SelectorData` is not rewritten

#### Scenario: Empty upstream publication clears pools and breaker and is idempotent

- **WHEN** a selector with upstreams is republished with an empty list or through `saveSelectorWithoutUpstreams`
- **THEN** healthy pools, unhealthy pools, and circuit-breaker state are cleared, `SelectorData.handle` remains `"[]"`, and repeated empty publications trigger no redundant discovery or selector writes

#### Scenario: Snapshot diffing is order-insensitive, aggregates duplicate weights consistently, is weight-sensitive, and is decoupled from health-pool drift

- **WHEN** duplicate `(protocol, url)` entries are published (such as `[A(1), A(9), B(10)]`) and then republished in a different order, after health checks move an upstream to the unhealthy pool, or with an unrelated upstream's weight changed (`[A(9), A(1), B(11)]`)
- **THEN** duplicates are merged by saturated weight sum into one entry per `(protocol, url)` so cold-start and incremental updates keep identical effective weights (`A=10`), reordering or health-pool drift emits no discovery or selector write, changing the aggregated snapshot (such as removing a non-zero duplicate or changing weight) republishes only discovery upstreams, and changing selector sort or conditions republishes only the selector

#### Scenario: Deletion, external discovery writes, missing cached selectors, and failed writes invalidate the snapshot baseline

- **WHEN** a selector is deleted (including default-backend ID `"1"` handoff), updated through public `saveOrUpdateDiscoveryUpstreamData`, missing from `BaseDataCache`, or encounters an exception during discovery publication
- **THEN** the next structured publication with an identical upstream list republishes instead of skipping; public discovery writes and failed discovery writes keep structured-management ownership active until `deleteSelectorData` clears it

#### Scenario: Legacy single-argument saves protect managed selectors even after snapshot invalidation while preserving legacy callers

- **WHEN** a selector managed by the snapshot contract is passed to single-argument `saveOrUpdateSelectorData(SelectorData)` (with an empty or legacy handle and changed sort), including after a failed discovery write, external discovery update, or missing cached selector
- **THEN** only selector metadata is updated with `handle = "[]"` and existing upstreams remain untouched until the selector is deleted (recreating a missing cached selector invalidates the stored snapshot while keeping ownership), while unmanaged selectors continue using legacy handle-derived publication

#### Scenario: Concurrent publish and delete remain consistent per selector

- **WHEN** structured publish and `deleteSelectorData` race concurrently on the same selector ID
- **THEN** per-selector locking ensures `BaseDataCache`, `UpstreamCacheManager`, and the repository snapshot converge to a consistent present or absent state

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8793#issuecomment-7283599393
- https://github.com/apache/shenyu/issues/8793#issuecomment-7959888864
- https://github.com/apache/shenyu/issues/8793#issuecomment-8188782067
