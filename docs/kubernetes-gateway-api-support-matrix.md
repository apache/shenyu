<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements.  See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License.  You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Kubernetes Gateway API support matrix

This document addresses #8067. It is the single source of truth for **what the ShenYu Kubernetes
Gateway API controller supports, on which versions, and what it explicitly does not support**.
It also records the limits of the claim itself: which parts have been exercised by tests, and
which parts have only been implemented but not yet certified.

Read it as three separate statements:

1. **Tested versions** — only the combinations in the table in [§1](#1-tested-versions) have
   been run. Anything else is untested, not "probably fine".
2. **Implemented, not necessarily tested** — [§3](#3-resource-support) to
   [§5](#5-what-happens-to-unsupported-input) describe what the code does. They were verified by
   reading the reconcilers and parsers and by the unit tests in `shenyu-kubernetes-controller`;
   only one end-to-end HTTPRoute case runs in CI, so "implemented" is a weaker claim than
   "tested".
3. **Conformance** — no official Gateway API conformance run has been recorded yet, so this
   controller **must not be described as conformant or certified** for any profile. See
   [§6](#6-conformance-status) for the concrete work that blocks a `GATEWAY-HTTP` run.

Everything below describes `shenyu-kubernetes-controller` plus
`shenyu-spring-boot-starter-k8s` at `2.7.2-SNAPSHOT`, following #6347.

## 1. Tested versions

| Component | Version used in CI | Notes |
| --- | --- | --- |
| Kubernetes | v1.31.0 (`kindest/node:v1.31.0`) | Any other minor version is untested. |
| Gateway API CRDs | standard channel **v1.5.1** (`standard-install.yaml`) | Minimum accepted bundle version is **v1.5.0**, because `referencegrants` serve `gateway.networking.k8s.io/v1` only from there. |
| Gateway API API version used by the controller | `gateway.networking.k8s.io/v1` | Only the v1 GA surface is read; v1alpha2/v1beta1-only fields are not. |
| Java | 17 | |
| Java Kubernetes client | `client-java` 17.0.2 | |
| Spring Boot | 3.3.1 | The controller is embedded in the data-plane JVM. |
| ShenYu | 2.7.2-SNAPSHOT | |

Upstream claims in this document (specification wording, condition reasons, field support levels
and the composition of the conformance suite's core test set) were read from the Gateway API
**v1.5.1** source (`apis/v1`, `pkg/features`, `conformance/tests`) rather than from memory. If the
pinned version changes, the affected statements must be re-derived — the profile's core feature
set has changed shape between minor versions before.

Version handling at startup:

- **Fail fast**: if any of `gatewayclasses`, `gateways`, `httproutes`, `referencegrants` is not
  served at `gateway.networking.k8s.io/v1`, the bootstrap refuses to start when
  `shenyu.k8s.mode=gateway-api`. A missing CRD set is a deployment error, never a silent
  degradation.
- **Degrade, do not fail**: the CRD bundle version is read from the
  `gateway.networking.k8s.io/bundle-version` annotation and reported through the GatewayClass
  `SupportedVersion` condition. An unannotated, unreadable or older CRD bundle keeps the
  controller running best-effort and flips `SupportedVersion=False` / `UnsupportedVersion`.
- **No version is pinned at the data-plane level**: the controller only relies on the v1 GA
  surface, so a newer CRD bundle is expected to work, but only v1.5.x is *tested*.

## 2. Deployment model assumed by this matrix

The controller is not a standalone deployment. It runs inside the same JVM as the ShenYu data
plane (`shenyu.k8s.mode=gateway-api`), and writes parsed config straight into the in-process
`BaseDataCache` — no admin, no database, no data-sync channel is involved.

Consequences that the rest of this document depends on:

- **A listener port must equal `server.port`** (default `9195`) **or be listed in
  `shenyu.k8s.gateway-api.listener-ports`**, which maps externally reachable listener ports (for
  example 80) to the served data-plane port. A listener on a port that is neither served nor mapped
  is rejected with `PortUnavailable`. The fronting Service/NodePort must forward mapped ports to the
  pod. `Gateway.status.addresses` is published from `shenyu.k8s.gateway-api.addresses`; `spec.addresses`
  remains ignored — see [§7.1](#71-listener-ports-require-explicit-configuration) and §7.9.
- **Only plain HTTP listeners are served.** `HTTPS`, `TLS` and every other protocol are rejected
  with `UnsupportedProtocol`; TLS termination is an external responsibility. Because the
  controller rejects such listeners, it does not claim the core `GATEWAY-HTTP` profile on its
  own. See [§7.2](#72-https-listeners-are-terminated-externally-decision).
- **Routes from all accepted Gateways share one selector space.** Isolation between Gateways is
  therefore only as strong as the hostname/path conditions themselves.
- **Filter translation uses the existing `request` and `redirect` plugins.** The gateway-api
  controller enables both plugins in the data-plane cache; deployments must put
  `shenyu-spring-boot-starter-plugin-request` and `shenyu-spring-boot-starter-plugin-redirect`
  on the classpath (the integrated-test app does). Their plugin order (`redirect` 110, `request`
  120) places both before `divide` (200); the `request` handle sets `deferHeaderModification` so
  header changes are applied by the upstream HTTP client after route selection.
- **Multiple replicas need no leader election**, but readiness must be gated on the
  `k8sCacheReadiness` health indicator, otherwise a cold pod serves traffic with empty config.
- Informers resync every 60s; ReferenceGrant changes and Namespace create, label update or delete
  events additionally re-queue affected routes. Namespace events include previously rejected routes.
- Gateway API mode requires cluster-scoped `get`, `list` and `watch` access to core `namespaces`,
  in addition to Services/Endpoints, `discovery.k8s.io` EndpointSlices and Gateway API resources.
  EndpointSlice informer sync participates in `k8sCacheReadiness`; its lifecycle is owned by the
  HTTPRoute informer factory.

## 3. Resource support

### 3.1 GatewayClass

| Field / behaviour | Support |
| --- | --- |
| `spec.controllerName` | Only `gateway.shenyu.apache.org/shenyu-controller`. Other classes are ignored entirely. |
| `spec.parametersRef` | **Rejected**: `Accepted=False`, reason `InvalidParameters`. ShenYu has no class-level parameters. |
| `status.conditions[Accepted]` | Written, with `observedGeneration` and stable `lastTransitionTime`. |
| `status.conditions[SupportedVersion]` | Written from the CRD bundle version (see §1). |
| `status.supportedFeatures` | The three core features plus `HTTPRouteBackendTimeout` and `HTTPRouteRequestTimeout`, sorted by name (§6). |
| Finalizer `gateway-exists-finalizer.gateway.networking.k8s.io` | Held while at least one Gateway references the class; released when the class is deleted or stops being managed by ShenYu. |

### 3.2 Gateway and listeners

| Field / behaviour | Support |
| --- | --- |
| `spec.listeners[].protocol` | `HTTP` only. `HTTPS`, `TLS` and everything else → listener `Accepted=False`, `UnsupportedProtocol`; TLS is terminated in front of the gateway (§7.2). |
| `spec.listeners[].port` | Must equal the data-plane port or be listed in `shenyu.k8s.gateway-api.listener-ports` (mapped to the data-plane port). Otherwise → listener `Accepted=False`, `PortUnavailable`. Mapped ports rely on the fronting Service/NodePort to reach the pod. |
| `spec.listeners[].hostname` | Honoured; intersected with `HTTPRoute.spec.hostnames`. Exact names and `*.` suffix wildcards, which match one or more leading labels (`*.example.com` matches `a.example.com` and `a.b.example.com`). |
| `spec.listeners[].allowedRoutes.namespaces.from` | `Same` (default), `All` and `Selector`. Selector evaluates the **route Namespace's labels**, with conjunctive `matchLabels` and `matchExpressions` (`In`, `NotIn`, `Exists`, `DoesNotExist`). An empty selector matches any present Namespace; a missing Namespace or malformed/missing selector denies attachment with `Accepted=False`, `NotAllowedByListeners`. |
| `spec.listeners[].allowedRoutes.kinds` | Honoured; absent means "all protocol-matching kinds", i.e. HTTPRoute. |
| `spec.listeners[].tls` | Ignored for HTTP listeners. `certificateRefs` are not watched or resolved; an HTTPS listener is still rejected by protocol (§7.2). |
| `spec.addresses` | **Ignored** — the controller does not bind the requested address (see §5.2). |
| `spec.infrastructure` | **Ignored** — no labels/annotations are propagated to generated resources, and `parametersRef` is not read. |
| `status.addresses` | Written from `shenyu.k8s.gateway-api.addresses`: IP literals use type `IPAddress`, other values `Hostname`; empty when unconfigured. `spec.addresses` is not honoured (see §7.9). |
| `status.listeners[]` | Written: `name`, `supportedKinds=[HTTPRoute]`, `attachedRoutes`, `conditions[Accepted,Programmed]`. |
| `status.conditions` | `Accepted` and `Programmed`. `Programmed=False` with `ListenersNotValid` when no listener is usable. |

`attachedRoutes` counts only routes actually bound to that listener, so it is accurate after
edits, deletion and restart; a Gateway deleted while routes still reference it has its parsed
config removed, and routes still bound to another ShenYu Gateway keep theirs.

### 3.3 HTTPRoute

Field-level support levels below follow the `Support:` annotations in the v1.5.1 API reference
where they exist, because that is what decides whether a gap can block core conformance.

| Area | Support |
| --- | --- |
| `spec.parentRefs[].group` / `.kind` | `gateway.networking.k8s.io` / `Gateway` (both optional). Foreign kinds are skipped without writing status, per spec. |
| `spec.parentRefs[].namespace` | Cross-namespace attachment allowed only by the listener's `allowedRoutes`; `ReferenceGrant` never applies to parentRefs. |
| `spec.parentRefs[].sectionName` | Honoured — but a non-matching value reports the wrong reason (§7.4). |
| `spec.parentRefs[].port` | Honoured — same reason problem. |
| `spec.hostnames` | Exact names and `*.` suffix wildcards (`*.example.com` matches one or more leading labels, so both `a.example.com` and `a.b.example.com` qualify, while the bare domain `example.com` does not). Empty means "any host". Response precedence across routes deviates for wildcard/wildcard ties (§7.7). |
| `spec.rules[].matches[].path` | `Exact`, `PathPrefix` (default), `RegularExpression`. `PathPrefix` matches on path element boundaries (`/foo` does not match `/foobar`). `RegularExpression` values are compiled with RE2 during parsing; an invalid pattern rejects the route with `Accepted=False`, `UnsupportedValue` (§7.12). API level: Core for Exact/PathPrefix, implementation-specific for RegularExpression. |
| `spec.rules[].matches[].method` | Honoured. API level: Extended, but exercised by a core test. |
| `spec.rules[].matches[].headers` | `Exact` and `RegularExpression`, name + value; header **names** are matched case-insensitively (Spring's header map), values case-sensitively. |
| `spec.rules[].matches[].queryParams` | `Exact` and `RegularExpression`, name + value. API level: Extended. |
| Match combination | Conditions inside one `matches` entry are AND-ed; multiple `matches` in a rule are OR-ed. CRD caps: 16 rules, 64 matches per rule, <128 matches per route, 16 headers and 16 query params per match. |
| Rule precedence | Spec order: hostname (exact > wildcard, more labels > fewer up to the six-label clamp in §7.7, none lowest), path (exact > longest prefix > regex), method present, header count, query count, then rule order. Rules are capped at 16 by the CRD, which fits the 4-bit rule-order field exactly. |
| Cross-route precedence | **Not implemented**: the spec's "oldest Route, then `namespace/name`" tie-break is missing (§7.6). |
| `spec.rules[].backendRefs[].kind` | **`Service` (core group) only.** Any other kind → `ResolvedRefs=False`, `InvalidKind`. |
| `spec.rules[].backendRefs[].port` | Required when the Service has more than one port; omitted with a single-port Service is resolved from it. |
| `spec.rules[].backendRefs[].weight` | Honoured, default `1`, `0` removes the backend from rotation. Weights are spread proportionally across endpoints, so replica count does not distort the split. |
| `spec.rules[].backendRefs[].namespace` | Requires a `ReferenceGrant`, otherwise `ResolvedRefs=False`, `RefNotPermitted` — the correct reason for this condition. |
| Backend resolution | Ready addresses from `EndpointSlice` objects selected by the `kubernetes.io/service-name` label; a slice endpoint is ready unless its `conditions.ready` is `false`. `IPv4` and `IPv6` slices are resolved (IPv6 upstream URLs are bracketed); slices with another `addressType` (for example `FQDN`) are skipped. Numeric and named `targetPort` are resolved via the Service spec and the slice ports. When no slice exists for the Service, the deprecated `Endpoints` object is used as a fallback. No ready address → `ResolvedRefs=False`, `BackendNotFound`. See §7.5. |
| `spec.rules[].filters` | Rule-level `RequestHeaderModifier` (`set`/`add`/`remove` → request plugin, applied by the HTTP client after route selection) and `RequestRedirect` (`scheme`/`hostname`/`port`/`statusCode`/`path` → redirect plugin, static `Location`; see the §7.3 spec deviation for query/suffix loss) are translated; see §7.3 for the mapping and limits. Any other filter type, or a malformed filter, rejects the route with `Accepted=False`, `UnsupportedValue` and no partial application. |
| `spec.rules[].backendRefs[].filters` | **Rejected** when non-empty: the route's whole config is removed and `Accepted=False`, `UnsupportedValue`. An empty array is accepted. See §5.1 and §7.11. |
| `spec.rules[].retry` | **Rejected**: the route's whole config is removed and `Accepted=False`, `UnsupportedValue`. The data plane always uses 3 retries. API level: Extended. |
| `spec.rules[].timeouts` | Extended. `request` bounds proxy execution through downstream completion, including retries and backoff. `backendRequest` bounds each backend call through the full response body. See §7.10. |
| `spec.rules[].sessionPersistence` | **Rejected**: the route's whole config is removed and `Accepted=False`, `UnsupportedValue`. Load balancing is always random. API level: Extended. |
| `spec.rules[].name` | Ignored; carries no routing semantics. API level: Extended. |
| `status.parents[]` | Written per parentRef with `controllerName`, `parentRef`, and `conditions[Accepted,ResolvedRefs]` including `observedGeneration`. |

Note on status semantics: HTTPRoute has no `Programmed` condition in the specification, and
this controller does not invent one. `Accepted=True` / `ResolvedRefs=True` means the route was
*validated and translated* into data-plane config; it is not a probe of the data plane itself.
That distinction is deliberate — do not read it as "traffic is flowing".

Note on wildcard hostnames: the API reference for `HTTPRouteSpec.Hostnames` defines `*.` as a
suffix match — "a match for `*.example.com` would match both `test.example.com`, and
`foo.test.example.com`, but not `example.com`" — so the multi-label behaviour in the two
rows above is spec-mandated rather than a ShenYu extension. The core test
`HTTPRouteHostnameIntersection` pins it in both directions: a listener hostname of
`*.wildcard.io` serves `foo.bar.wildcard.io` while the bare `wildcard.io` is rejected, and a
route hostname of `*.anotherwildcard.io` serves `foo.bar.anotherwildcard.io`.

### 3.4 ReferenceGrant

| Field / behaviour | Support |
| --- | --- |
| `spec.from` | Matched on group/kind `gateway.networking.k8s.io`/`HTTPRoute` and `namespace` (the route's namespace). |
| `spec.to` | Matched on group (`""` for core), kind (`Service`) and name (omitted = any name). |
| Status | None written — ReferenceGrant has no status per spec. |
| Change propagation | Creating or deleting a grant immediately re-queues the routes that reference the grant's namespace; revocation therefore stops traffic at once instead of at the next resync. |

## 4. Status contract

| Resource | Conditions written | `observedGeneration` |
| --- | --- | --- |
| GatewayClass | `Accepted`, `SupportedVersion` | Yes |
| Gateway | `Accepted`, `Programmed`; per-listener `Accepted`, `Programmed` | Yes |
| HTTPRoute | per-parent `Accepted`, `ResolvedRefs` | Yes |
| ReferenceGrant | none | n/a |

Invariants that the implementation maintains:

- A status patch is skipped when the desired state equals the existing state, so steady state
  causes no `resourceVersion` churn and no reconcile loop.
- `lastTransitionTime` is preserved across reconciles while the status value is unchanged.
- Conditions that carry ShenYu's verdict are only rewritten for Gateways/GatewayClasses the
  controller still manages; when ownership is lost, `Accepted` is flipped to `False` rather
  than left stale at `True`.
- `HTTPRoute.status.parents` entries written by **other** controllers are preserved verbatim;
  ShenYu only replaces its own `controllerName` entries. Multiple Gateways in the same
  `parentRefs` each get their own status entry.
- A status patch that the API server rejects is requeued with exponential backoff (1 s, 2 s,
  4 s, 8 s, 16 s, capped at 30 s) until it succeeds; the backoff resets after a successful
  patch. See §7.13.

## 5. What happens to unsupported input

Unsupported input falls into three classes. The classification is deliberate and is the reason
`Accepted=True` alone is not a promise that everything in the resource is honoured.

### 5.1 Rejected — fail-closed, visible in status

| Input | Outcome |
| --- | --- |
| Unsupported or malformed route-level `filters` (for example `URLRewrite`, `RequestMirror`, `ResponseHeaderModifier`, a `RequestRedirect` with `backendRefs` or without a `hostname`) | Route config removed entirely, `Accepted=False` / `UnsupportedValue`. Supported `RequestHeaderModifier` and `RequestRedirect` filters are translated per §7.3. |
| `rules[].retry`, `rules[].sessionPersistence`, non-empty `rules[].backendRefs[].filters` | The rule is rejected instead of silently ignored; the route config is removed entirely and `Accepted=False` / `UnsupportedValue` with the offending field in the message. |
| Invalid `RegularExpression` in `path`, `headers` or `queryParams` | The rule is rejected; the route config is removed entirely and `Accepted=False` / `UnsupportedValue` with the match index and field in the message (§7.12). |
| Non-Service `backendRef`, missing Service/Endpoints/EndpointSlice, denied cross-namespace reference | Only that backend is dropped; its declared weight becomes a fail-target (`127.0.0.1:1`, connection refused) so the invalid share fails instead of silently re-flowing onto healthy backends. `ResolvedRefs=False` with `InvalidKind` / `BackendNotFound` / `RefNotPermitted`. |
| Namespace selector mismatch, missing Namespace or malformed selector; disallowed route kind | Route not attached to that listener, `Accepted=False` with `NotAllowedByListeners` if no other listener accepts. |
| Listener with unsupported protocol or port, unmatched `sectionName`/port | Route not attached, `Accepted=False` with `UnsupportedProtocol` / `PortUnavailable` / `UnsupportedValue`. |

In all three cases the request either fails or reaches nothing: routing is never broadened, and
never silently redirected to a backend the author did not ask for.

The fail-target is effective, not cosmetic: the divide plugin defaults to retry strategy
`CURRENT` (retry the *same* upstream, `RetryEnum.CURRENT`), so a refused `127.0.0.1:1` stays
refused for all 3 retries and the request ends 5xx. The cost is four refused connect attempts on
that share of traffic, which is why it must stay a loopback address.

### 5.2 Silently ignored — documented, not rejected

The following Gateway-level fields are read by the CRD, accepted by the controller, **and then
not honoured**. The Gateway remains `Accepted=True`. Route-level fields are no longer ignored:
`rules[].retry`, `rules[].sessionPersistence` and non-empty `rules[].backendRefs[].filters` are
rejected with `Accepted=False` / `UnsupportedValue` (§5.1).

| Field | Current behaviour |
| --- | --- |
| `Gateway.spec.addresses` | Ignored; the controller does not bind the requested address. |
| `Gateway.spec.infrastructure` | Ignored; nothing is propagated to generated resources. |

Neither broadens routing, so they are not correctness bugs of the kind §5.1 prevents; they are
documented here as the remaining gaps of the Gateway support claim.

### 5.3 Narrowed

Match `type` on headers and queryParams: only `Exact` and `RegularExpression` are interpreted;
any other enum value would be evaluated as case-sensitive `Exact`. At v1.5.1 those are the only
two values in the CRD, so the branch is currently unreachable — it is defensive coding for a
future enum value, not a live limitation.

### 5.4 Documented behaviour that looks like a gap but is not

These were checked against the v1.5.1 specification and are within the implementations'
discretion. They are listed so that nobody "fixes" them or re-reports them:

- **Repeated header or query parameter names**: only the first value is matched. The spec says
  the representation of a repeated header is implementation-specific, and for query params the
  behaviour "is purposely left undefined" with a *recommendation* to match the first value.
- **`RegularExpression` dialect**: matching is RE2 (`com.google.re2j`), full-match. The API
  reference marks RegularExpression support implementation-specific and asks implementations to
  document their dialect, which is exactly what this line does.
- **Path matching on the raw, undecoded path** (`%2F` stays `%2F`): the v1.5.1 API reference
  states no normalisation requirement for HTTPRoute path matching.

## 6. Conformance status

**No official conformance run has been recorded. This controller is not certified for any
profile and must not be described as such.**

Under the external TLS termination decision in §7.2, the controller alone does not claim the
`GATEWAY-HTTP` profile either. The core test `HTTPRouteHTTPSListener` declares a Gateway whose
only listener is HTTPS on 443 and first requires `GatewayAndHTTPRoutesMustBeAccepted`; this
controller rejects that listener with `UnsupportedProtocol`, so the test remains blocked by the
controller's HTTPS listener rejection regardless of any external TLS terminator and of any §7.1
port mapping. The `supportedFeatures` list in §6.1 names the resource kinds the controller
implements; it is not a claim that the profile passes unaided.

### 6.1 What is declared

The controller advertises the three v1.5.1 core features and the two Extended HTTPRoute
timeout features. The named upstream cases are HTTPRouteTimeoutRequest and
HTTPRouteTimeoutBackendRequest. Local HTTP routing tests exercise timeout behavior for both
HTTP clients. An official conformance run is still outstanding.

### 6.2 What a core `GATEWAY-HTTP` run actually requires

Core is not "resources only". At v1.5.1 the suite has 33 core tests, 24 of them HTTPRoute tests
including `HTTPRouteMatching`, `HTTPRouteExactPathMatching`, `HTTPRouteHeaderMatching`,
`HTTPRouteListenerHostnameMatching`, `HTTPRouteHostnameIntersection`, `HTTPRoutePathMatchOrder`,
`HTTPRouteMatchingAcrossRoutes`, `HTTPRouteWeight`, `HTTPRouteCrossNamespace`,
`HTTPRouteReferenceGrant`, `HTTPRouteObservedGenerationBump` and the invalid-input tests. Most of
those ShenYu already implements per §3. `HTTPRouteRequestHeaderModifier` and
`HTTPRouteRedirectHostAndStatus` are covered by the filter translation in §7.3, and
`HTTPRouteServiceTypes` by the EndpointSlice resolution in §7.5 (unit tests only; not yet run
by the official suite). The following **core** tests fail today, each because of a gap in §7:

| Core test | Blocked by |
| --- | --- |
| every test (suite dials the Gateway's declared port) | §7.1 mapped ports must be configured and forwarded by the fronting Service |
| `HTTPRouteHTTPSListener` | §7.2 HTTPS listener rejected by the controller (the §7.1 port mapping does not accept it); not claimed by the controller alone |
| `HTTPRouteInvalidParentRefNotMatchingSectionName`, `HTTPRouteInvalidParentRefNotMatchingListenerPort`, `HTTPRouteInvalidParentRefSectionNameNotMatchingPort` | §7.4 wrong `Accepted` reason (`NoMatchingParent` expected) |
| `HTTPRouteInvalidCrossNamespaceParentRef` | §7.4 wrong `Accepted` reason (`NotAllowedByListeners` expected) |

A full run of the *Extended* suite (response header modification, rewrites,
mirrors, CORS, backend-scoped filters, `TLSRoute`-dependent cases such as
`HTTPRouteDisallowedKind`) is out of scope until the core set passes.

### 6.3 Rules for wiring the suite up

The feature list passed to the suite must be derived from the exact upstream version recorded in
§1, and any feature that has to be skipped must be listed as a known gap here in the same PR. A
green job with silently skipped features is worse than a red job.

## 7. Known limitations / open gaps

Ordered by what blocks what. §7.1, §7.2 and §7.4 each block the core `GATEWAY-HTTP` run;
§7.2 also records the external-termination decision that keeps the profile out of the
controller-alone claim, §7.3 records the filter mapping that clears the two filter tests and
§7.5 the EndpointSlice migration that removes the `HTTPRouteServiceTypes` blocker; the rest are
correctness or completeness gaps to be scheduled. Everything here was verified against the
source of this repository and, where it concerns the specification, against Gateway API
v1.5.1.

### 7.1 Listener ports require explicit configuration

`GatewayReconciler` accepts a listener when its port equals `server.port` or is listed in
`shenyu.k8s.gateway-api.listener-ports` (for example `[80]`), which maps externally reachable
listener ports to the served data-plane port. Ports that are neither served nor mapped still get
`PortUnavailable`. The mapping is explicit configuration and is not validated against the Service
or NodePort that fronts the pod; the operator must expose each mapped port to the pod. The kind
integration case declares listener port 80, exposes it through the NodePort Service and calls the
published `localhost` address. The conformance suite's base manifests use 80 (HTTP) and 443
(HTTPS); 80 can now be served with a configured mapping, while 443 still needs §7.2.

### 7.2 HTTPS listeners are terminated externally *(decision)*

**Decision:** keep plain `HTTP` listeners only and treat TLS termination as an external
responsibility. `HTTPS`/`TLS` listeners are rejected with `UnsupportedProtocol`, and
`tls.certificateRefs` are not watched or resolved. Section 6 therefore stops claiming
`GATEWAY-HTTP` for the controller alone.

The core test `HTTPRouteHTTPSListener` creates a Gateway whose only listener is HTTPS on 443 and
first requires `GatewayAndHTTPRoutesMustBeAccepted`. Because this controller rejects that
listener with `UnsupportedProtocol`, the `Accepted` condition is never satisfied, so the test
remains blocked by the controller's HTTPS listener rejection regardless of any external TLS
terminator in front of the Gateway and of any §7.1 port mapping.

**Reasoning:** terminating TLS in the data plane is feasible — ShenYu already has per-host SNI
certificates (`ShenyuSniAsyncMapping`) from the Ingress path — but it depends on unsettled work:

- The listener port mapping (§7.1) maps an external listener port onto the single served data-plane
  port; it does not terminate TLS, and an `HTTPS`/`TLS` listener is rejected by protocol before any
  port mapping applies.
- `certificateRefs` need a Secret informer with `get`/`list`/`watch` RBAC, cross-namespace
  `ReferenceGrant` checks and `ResolvedRefs=False` conditions (`InvalidCertificateRef`,
  `RefNotPermitted`) on listeners, plus reconciliation on certificate rotation. None of this
  exists for Gateway API today.
- `ShenyuSniAsyncMapping` matches a wildcard against a single label, while Gateway API listener
  hostnames treat `*.example.com` as matching multiple labels, so SNI certificate selection
  would need alignment before it could be called conformant.

Native HTTPS listeners remain a possible follow-up once certificate ownership is settled; this
decision only records that the profile is not claimed without them.

### 7.3 HTTPRoute core filters map to request and redirect plugins *(resolved)*

Rule-level `RequestHeaderModifier` and `RequestRedirect` are translated onto the existing request
and redirect plugins. Every other filter type (`ResponseHeaderModifier`, `URLRewrite`,
`RequestMirror`, CORS, `ExtensionRef`, …) or a malformed filter still rejects the route with
`Accepted=False` / `UnsupportedValue`, so a route is never partially applied.

- **`RequestHeaderModifier`** — `set`, `add` and `remove` map to `RequestHandle.header`
  (`setHeaders`, `addHeaders`, `removeHeaderKeys`) with `deferHeaderModification: true` and are
  emitted as a `request` plugin selector/rule with the same hostname and match conditions and
  the same precedence sort as the divide selector. Request plugin order 120 runs before divide
  200, but the header change is deferred: the exchange headers stay unmodified so the divide
  selector/rule conditions (including a header match on the same header the filter modifies)
  still match the original request, and `WebClientPlugin`/`NettyHttpClientPlugin` apply the
  modification to the outgoing upstream request headers. Header names are matched
  case-insensitively by the plugin; the handle stores one value per header name, and duplicate
  `RequestHeaderModifier` filters are rejected.
- **`RequestRedirect`** — `scheme` (default `http`), `hostname`, `port`, `statusCode` (301, 302,
  303, 307, 308; default 302) and `path` (`ReplaceFullPath` or `ReplacePrefixMatch`) build a
  static `RedirectHandle.redirectURI` and are emitted as a `redirect` plugin selector/rule with
  the same conditions and sort. Redirect plugin order 110 short-circuits the request chain. A
  rule carrying `RequestRedirect` must not declare `backendRefs`.

**Spec deviation (static `Location`).** `RedirectPlugin` only serves a static
`RedirectHandle.redirectURI`, so `RequestRedirect` is accepted as a static translation and its
`Location` differs from Gateway API semantics whenever the request has a query string or a
`PathPrefix` suffix deeper than the matched prefix: the query string is not preserved, and
neither an unmodified `PathPrefix` match nor `ReplacePrefixMatch` appends the remaining request
path suffix. The core `HTTPRouteRedirectHostAndStatus` test requests the exact prefix paths
without a query string, so it is unaffected; routes that rely on suffix or query preservation
remain a known deviation until `RedirectPlugin` supports request-derived templates.

Limits of the static translation, all visible in the code and tests:

- `hostname` is required: `RedirectPlugin` has no request-host template, so a redirect without
  `hostname` is rejected rather than guessed.
- Without a path modifier the Location path is the matched static `Exact`/`PathPrefix` value;
  a `RegularExpression` path match without a path modifier is rejected. `ReplacePrefixMatch`
  requires exactly one explicit `PathPrefix` match and uses the replacement value as the static
  path (see the spec deviation above for the dropped suffix and query string).
- An omitted `port` is not derived from the listener port (http:80 and https:443 are omitted when
  the port is explicit); the default scheme when omitted is `http`.
- `RequestHeaderModifier` combined with `RequestRedirect` is accepted, but the redirect
  short-circuits before the request plugin so the header change has no upstream to apply to.
- `backendRefs[].filters` are rejected when non-empty, as are `retry` and `sessionPersistence` (§5.1, §7.11 and §7.10).

### 7.4 Route rejection reasons deviate from the specification *(blocks conformance)*

The v1.5.1 API reference is explicit:

- `NotAllowedByListeners` — "the route has not been accepted by a Gateway because the Gateway has
  no Listener whose `allowedRoutes` criteria permit the route".
- `NoMatchingParent` — "a Route ParentRef specifies a Port and/or SectionName that does not match
  any Listeners in the Gateway".

ShenYu reports `NotAllowedByListeners` for `allowedRoutes` policy denials, including Namespace
selectors and route kinds. Unmatched parent sections/ports still report `UnsupportedValue`
(`HTTPRouteReconciler#evaluateListeners`) instead of `NoMatchingParent`; the remaining listener
status alignment is tracked separately in #8163 / PR #8239. `RefNotPermitted` remains reserved
for denied backend references in `ResolvedRefs`. No official conformance result is claimed.

### 7.5 Backend resolution uses `EndpointSlice` *(resolved)*

`HttpRouteParser` reads `discovery.k8s.io/v1` `EndpointSlice` objects selected by the
`kubernetes.io/service-name` label, matching the slice port name or number through the Service
spec's `targetPort`. `IPv4` and `IPv6` slices are resolved; IPv6 endpoint addresses are bracketed
in the upstream `host:port` authority, and slices with any other `addressType` (for example
`FQDN`) are skipped and leave the backend unresolved (`BackendNotFound`). This covers Services
whose endpoints exist only as manually created EndpointSlices (the shape used by
`HTTPRouteServiceTypes`) and removes the reliance on the deprecated `Endpoints` API for Gateway
API routing.

The Endpoints informer stays as a fallback: when no EndpointSlice exists for a Service, the
controller still resolves the legacy `Endpoints` object, so existing clusters and Ingress
workloads keep working. Ingress parsers (Divide/Dubbo/SOFA/gRPC/WebSocket) remain on `Endpoints`
in this change; migrating them is a separate follow-up. EndpointSlice add/update/delete events
re-queue routes through the same `backendService` index as Endpoints and Service events.

### 7.6 No cross-Route tie-break

The spec requires that when precedence ties remain across Routes, the winner is the Route with the
oldest creation timestamp, then the first in `namespace/name` order. The selector sort encodes
hostname/path/method/header/query/rule order only, so cross-route ties fall through to data-cache
insertion order — i.e. the winner is effectively arbitrary and can change after a restart.

### 7.7 Wildcard hostname precedence loses specificity beyond six labels

For two intersecting wildcard hostnames the spec ranks by "characters in a matching hostname";
`HttpRouteParser#hostnameScore` ranks by wildcard label count and clamps it with
`Math.min(suffixLabelCount, 6)`. Below the clamp the two orderings agree, because two wildcards
that both match one hostname must have suffixes where one contains the other, and the longer
suffix then has both more labels and more characters. At or above the clamp they diverge:
`*.a.b.c.d.e.com` and `*.x.a.b.c.d.e.com` both score 6, both match `h.x.a.b.c.d.e.com`, and the
remaining path/method/header/query/rule-order fields — not the hostname — then decide the winner,
so the less specific `*.a.b.c.d.e.com` can win. Exact-versus-wildcard ordering is correct.

### 7.8 A `matches` entry with more than 16 conditions escapes the padding

The data plane picks a selector by **condition count first**, then sort
(`AbstractShenyuPlugin#matchSelector`). The parser neutralises that by padding every selector to
16 conditions so the packed sort alone decides. The CRD allows up to 34 conditions in one match
(path + method + 16 headers + 16 query params), and any match above 16 then wins by condition
count, overriding hostname/path precedence.

### 7.9 `Gateway.status.addresses` comes from configuration

`status.addresses` is published from `shenyu.k8s.gateway-api.addresses` (IP literals use
`IPAddress`, other values `Hostname`) and is updated on reconcile, so it is stable across pod
restarts and Service changes. `spec.addresses` and `spec.infrastructure` remain ignored: the
controller does not bind requested addresses or derive them from the fronting Service.

### 7.10 HTTPRoute timeouts and retry defaults

Without either timeout the generated Divide rule uses its legacy 3000 ms timeout and three retries.
Specifying either field enables separate deadlines. An omitted backend budget defaults to 3000 ms;
an omitted request budget adds no route-wide deadline. Zero disables that particular route timer.
When both values are zero, the retry count still applies, but the route imposes no time limit on
an attempt or on the retry sequence. A stalled backend then relies solely on independently
configured connection and transport timeouts. Values use the v1.5.1 Gateway API duration
grammar, including compound values such as `1s250ms`. A malformed value or a backend duration
greater than a finite explicit request duration withdraws the route and reports
`Accepted=False/UnsupportedValue`.

The request budget starts at Divide execution and includes backend selection, all attempts, backoff,
and downstream writing. Each backend attempt has a fresh budget through backend body completion.
A terminal timeout before downstream commitment yields 504. After commitment the stream terminates.
The controller does not honour `rules[].retry` and `rules[].sessionPersistence`: a rule declaring
either is rejected with `Accepted=False/UnsupportedValue` (§5.1).

### 7.11 `backendRefs[].filters` is rejected instead of ignored

A non-empty backend-scoped filter list (for example `BackendRequestHeaderModifier`) rejects the
rule: the route config is removed and status reports `Accepted=False` / `UnsupportedValue` with
`backendRefs[].filters is not supported by ShenYu`. An empty array is accepted. The spec marks
backend-scoped filter support implementation-specific, so rejecting is allowed and keeps the
status honest instead of silently dropping the filter.

### 7.12 `RegularExpression` values are validated at reconcile time

`path`, `headers` and `queryParams` values with `type: RegularExpression` are compiled with RE2
(`com.google.re2j`) during parsing, matching the data plane's engine. A pattern that is malformed
for RE2 (a PCRE-only lookahead, a backreference) rejects the rule and reports `Accepted=False` /
`UnsupportedValue` with `matches[i].<field> has an invalid RegularExpression: ...` instead of
failing every request at runtime.

### 7.13 A rejected status patch is requeued with backoff

`sendStatusPatch` reports whether the API server accepted the patch. A rejected patch requeues
the route with exponential backoff starting at 1 s and capped at 30 s; the failure counter resets
after a successful patch, so status converges without waiting for the 60 s informer resync.

### 7.14 Out of scope for #8067

`GRPCRoute`, `TLSRoute` and `BackendTLSPolicy` are deliberately not covered here; they are
separate follow-ups after the HTTP profile is stable. `GRPCRoute` and `BackendTLSPolicy` were
evaluated in #8171; see
[`docs/grpcroute-and-backendtlspolicy-evaluation.md`](grpcroute-and-backendtlspolicy-evaluation.md)
for the reuse analysis, prerequisites and the decision to defer each: `GRPCRoute` pending the
native gRPC core and HTTP/2 listener support, and `BackendTLSPolicy` as a separate follow-up
pending per-upstream TLS and controller support. `TLSRoute` remains untracked by that note.

### 7.15 Claims checked and withdrawn

Kept for the record, so these are not re-added as gaps without new evidence:

- ~~Rule order collapses beyond 16 rules~~ — the CRD caps `rules` at 16 entries and all 16 rule
  indexes still produce distinct sort values.
- ~~Header/query matching only reads the first value is non-conformant~~ — the specification
  leaves this implementation-specific and recommends the first value (§5.4).
- ~~Match `type` narrowing hits real inputs~~ — at v1.5.1 the enum has only `Exact` and
  `RegularExpression`, both implemented.

## 8. How to reproduce

CI job: `.github/workflows/integrated-test-k8s-gateway-api.yml` — kind v1.31.0, Gateway API
standard CRDs v1.5.1, ShenYu deployed from
`shenyu-integrated-test/shenyu-integrated-test-k8s-gateway-api-http/deploy/deploy-shenyu.yaml`,
HTTPRoute case from `shenyu-examples/shenyu-examples-http/k8s/gateway-api.yml`.

Locally, the same shape:

```bash
kind create cluster --image=kindest/node:v1.31.0 \
  --config=shenyu-integrated-test/shenyu-integrated-test-k8s-gateway-api-http/deploy/kind-config.yaml
kubectl apply -f https://github.com/kubernetes-sigs/gateway-api/releases/download/v1.5.1/standard-install.yaml
# build + load the images, then:
kubectl apply -f shenyu-examples/shenyu-examples-http/k8s/shenyu-examples-http.yml
kubectl apply -f shenyu-integrated-test/shenyu-integrated-test-k8s-gateway-api-http/deploy/deploy-shenyu.yaml
kubectl apply -f shenyu-examples/shenyu-examples-http/k8s/gateway-api.yml
```

Unit-level coverage for the claims in §3–§5 lives in
`shenyu-kubernetes-controller/src/test/java/org/apache/shenyu/k8s/` (reconcilers, parsers,
`GatewayApiCrdVerifierTest`, `GatewayApiCrdVersionsTest`).

## 9. Maintenance rules

- Any PR that changes controller behaviour updates this document in the same PR.
- Any PR that widens the claimed version range updates §1 **and** the kind image / CRD bundle
  version in `.github/workflows/integrated-test-k8s-gateway-api.yml`, and re-derives §6 from the
  new version's conformance suite.
- Any PR that adds a feature updates §3, §5 and, when conformance is wired up, the declared
  feature list together. The three must never disagree.
- Known gaps move from §7 into §3 only when a test in this repository fails without the fix.
- A withdrawn claim (§7.15) may only be reinstated together with the evidence that contradicts
  it.
