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

# GRPCRoute and BackendTLSPolicy evaluation

This note delivers the evaluation tracked by #8171, a follow-up to the Gateway API support matrix
(#8067). It records whether `GRPCRoute` and `BackendTLSPolicy` can be built on the existing
controller and data plane, what is missing, and whether to implement, defer or decline them.
No implementation is included.

Baseline: Apache ShenYu `2.7.3-SNAPSHOT` at master `05d6c7b1b`, Gateway API standard channel
**v1.5.1**, and the controller described in
[`docs/kubernetes-gateway-api-support-matrix.md`](kubernetes-gateway-api-support-matrix.md).

## 1. Current Gateway API controller surface

The controller is an in-process Spring Boot auto-configuration
(`shenyu-kubernetes-controller` plus `shenyu-spring-boot-starter-k8s`) that runs in gateway-api
mode and writes selectors, rules and metadata directly into the data-plane caches.

- Watched resources and startup gate: `GatewayApiCrdVerifier` requires `gatewayclasses`,
  `gateways`, `httproutes` and `referencegrants` at `gateway.networking.k8s.io/v1`;
  `GatewayApiControllerConfiguration` creates informers for those resources plus Services,
  Endpoints and Namespaces. There is no `GRPCRoute`, `BackendTLSPolicy` or `ConfigMap` informer.
- Gateways: `GatewayReconciler` accepts only `HTTP` listeners
  (`GatewayApiConstants.PROTOCOL_HTTP`) whose `port` equals `server.port`
  (`GatewayReconciler#buildAcceptedStatus`). HTTPS/TLS and any other protocol are reported as
  `Accepted=False` / `UnsupportedProtocol`; a different port is `PortUnavailable`.
- GatewayClass: `GatewayClassReconciler#SUPPORTED_FEATURES` advertises only
  `Gateway`, `HTTPRoute`, `HTTPRouteBackendTimeout`, `HTTPRouteRequestTimeout` and
  `ReferenceGrant`.
- HTTPRoute: `HttpRouteParser` resolves Services through `Endpoints`, packs match precedence into
  the Divide selector sort, and produces Divide selectors/rules. `HTTPRouteReconciler` handles
  parentRef/listener attachment, status conditions and cache publication. Its parentRef,
  hostname-intersection and status patterns are reusable for another route type, while the parser
  and selector-sort encoding are HTTPRoute-specific.
- Ingress gRPC: `GrpcParser` translates Ingress paths and service annotations into `grpc` plugin
  `SelectorData`, `RuleData` and `MetaData` (`GrpcUpstream` selector handles and `GrpcRuleHandle`).

## 2. GRPCRoute

### 2.1 API surface in Gateway API v1.5.1

`GRPCRoute` is `gateway.networking.k8s.io/v1` in the standard channel
([`apis/v1/grpcroute_types.go`](https://github.com/kubernetes-sigs/gateway-api/blob/v1.5.1/apis/v1/grpcroute_types.go)).

- `spec.parentRefs` and `spec.hostnames` follow the same attachment and wildcard rules as
  `HTTPRoute`.
- `spec.rules[].matches[]` contains `method` (`type: Exact` or `RegularExpression`, `service`,
  `method`) and `headers` (`type: Exact` or `RegularExpression`, `name`, `value`). Omitting
  `matches` matches every gRPC request.
- `spec.rules[].filters` uses `GRPCRouteFilter`; core filter types include
  `RequestHeaderModifier` and `ResponseHeaderModifier`. `spec.rules[].backendRefs` carries
  weighted Service backends; `sessionPersistence` is Extended.
- Precedence follows hostname, method/header specificity, rule order, and the same cross-Route
  tie-break (`creationTimestamp`, then `namespace/name`) as HTTPRoute.
- Status uses `status.parents[]` with `Accepted` and `ResolvedRefs` conditions per parentRef,
  the same condition model as `HTTPRoute`.
- Protocol requirement: the specification requires HTTP/2 over cleartext (h2c, prior knowledge)
  for `HTTP` listeners and HTTP/2 via ALPN for `HTTPS` listeners; an implementation that cannot
  serve HTTP/2 on a listener must report that listener `Accepted=False` /
  `UnsupportedProtocol`.

### 2.2 Conformance profile

`GATEWAY-GRPC` is defined in
[`conformance/utils/suite/profiles.go`](https://github.com/kubernetes-sigs/gateway-api/blob/v1.5.1/conformance/utils/suite/profiles.go)
with core features `SupportGateway`, `SupportReferenceGrant` and `SupportGRPCRoute`. The core
conformance tests for `GRPCRoute` are exact method matching, header matching, listener hostname
matching and weighted backends (`grpcroute-exact-method-matching`,
`grpcroute-header-matching`, `grpcroute-listener-hostname-matching`, `grpcroute-weight`).
Named rules (`GRPCRouteNamedRouteRule`) are an Extended feature. The suite's base Gateway
manifests declare an `HTTP` listener on port 80, so the profile requires h2c prior-knowledge
serving as well as the listener-port and listener-protocol gaps already tracked by #8067.

### 2.3 What ShenYu already has

- The existing `grpc` plugin is an **HTTP/JSON to gRPC bridge**, not a native gRPC proxy:
  `GrpcPlugin#checkMetaData` requires `MetaData` with non-blank `serviceName` and `methodName`;
  `parameterTypes` is optional and, when non-blank, only makes the request body mandatory
  (`GrpcPlugin#doExecute`). `ShenyuGrpcClient#call` builds `DynamicMessage` requests from a JSON
  body (`JsonMessage.buildJsonMessageList`) and invokes the named method through a dynamic
  marshaller. It does not accept gRPC-framed protobuf request bodies, forward the incoming
  `:path` (`/package.Service/Method`), or relay arbitrary gRPC status/trailers/streaming
  semantics.
- `GrpcParser` maps Ingress host/path rules and Service annotations to `grpc` selectors, rules and
  metadata; its Service/Endpoints resolution and `GrpcUpstream`/`GrpcRuleHandle` models are
  reusable, but it is driven by Ingress annotations rather than `GRPCRoute` matches.
- The native gRPC proxy design in
  [`docs/grpc-proxy-architecture.md`](grpc-proxy-architecture.md) has only M0 (the design note)
  merged; its M1–M6 milestones (native protocol core, resource safety, governance,
  Admin/starter integration, integration tests) are not implemented. The design explicitly lists
  `GRPCRoute` integration as later work.

### 2.4 Gaps and prerequisites

1. **HTTP/2 listener**: the controller only accepts `HTTP` listeners on `server.port`, and the
   gateway must serve h2c prior-knowledge or ALPN HTTP/2 on the served port. This overlaps #8165
   (listener port decoupling) and #8167 (HTTPS listeners) and requires an HTTP/2 transport
   decision for the gateway server.
2. **Native gRPC forwarding**: GRPCRoute needs a proxy that forwards native gRPC requests to
   weighted Service backends, or a deliberate bridge mapping that terminates gRPC. The native
   path is the `#8184` native gRPC proxy core (M1+), which does not exist yet on master.
3. **GRPCRoute controller**: new informer and reconciler (attachment, hostname intersection,
   method/header matches, weights, filters, status, conflict/precedence including the missing
   cross-Route tie-break tracked by #8168), plus CRD verifier/RBAC/`GatewayClass`
   `supportedFeatures` updates when enabled.
4. **Filter and precedence mapping**: core filters and method/header precedence need a selector
   contract for native gRPC routes; the HTTPRoute condition packing cannot be reused unchanged.

### 2.5 Decision

**Defer implementation; do not decline.** `GRPCRoute` is a natural consumer of the native gRPC
proxy, but building it before M1 would either duplicate a proxy inside the Gateway API controller
or wrap the JSON bridge with a second translation layer. Recommended sequence after the
`GATEWAY-HTTP` core blockers are cleared:

1. Land the `#8184` native protocol core (M1) and HTTP/2/h2c listener support.
2. Add a `GRPCRoute` reconciler reusing parentRef/hostname attachment, Service/Endpoints
   resolution and status conventions, with Exact method/header matching and weighted backends.
3. Add named rules, core filters, RegularExpression matching and `GATEWAY-GRPC` conformance
   coverage.

## 3. BackendTLSPolicy

### 3.1 API surface in Gateway API v1.5.1

`BackendTLSPolicy` is `gateway.networking.k8s.io/v1` in the standard channel and is a Direct
Attached Policy
([`apis/v1/backendtlspolicy_types.go`](https://github.com/kubernetes-sigs/gateway-api/blob/v1.5.1/apis/v1/backendtlspolicy_types.go)).

- `spec.targetRefs` selects a backend (Extended: a Kubernetes Service referenced by HTTPRoute
  `backendRefs`). Multiple policies targeting the same Service are resolved by oldest creation
  timestamp, then alphabetical `namespace/name`; non-winning policies report
  `Accepted=False` / `Conflicted`.
- `spec.validation.hostname` is Core: it is used as the TLS SNI sent to the backend and, unless
  `spec.validation.subjectAltNames` is specified, as the hostname authenticated against the
  backend certificate. When `subjectAltNames` is specified, `hostname` may be used for
  certificate selection but MUST NOT be used for authentication (add it to the SAN list if it
  should authenticate).
- `spec.validation.caCertificateRefs` is Core for a single reference to a ConfigMap; invalid
  references must set `ResolvedRefs=False` and make requests fail with 5xx.
  `spec.validation.wellKnownCACertificates` (`System`) is Implementation-specific.
  `spec.validation.subjectAltNames` is Extended.
- Status conditions include `Accepted` and `ResolvedRefs` with `observedGeneration`.

### 3.2 Conformance profile and tests

`SupportBackendTLSPolicy` is a Core feature of the policy and an Extended feature set of the
`GATEWAY-HTTP` profile (`profiles.go`, `pkg/features/backendtlspolicy.go`); it is not a core
`GATEWAY-HTTP` profile requirement. Conformance tests cover a valid re-encrypting policy,
SAN validation (`SupportBackendTLSPolicySANValidation`, Extended), conflict resolution, invalid
CA references/kinds and observed-generation bumps.

### 3.3 What ShenYu already has

- Divide upstreams (`DivideUpstream`, extending `CommonUpstream`) carry a `protocol`
  (`http://` or `https://`), `upstreamUrl` (`host:port` from endpoints), weight, warmup, status
  and namespace/gray/health-check fields. The load-balancer `Upstream` entity (populated from
  `UpstreamProps`) carries `url`, weight, warmup, status and optional `instanceId`.
  `Upstream#buildDomain` concatenates the protocol and URL; `URIPlugin` builds the outbound URI.
- The HTTP client is a shared WebClient / Reactor Netty `HttpClient`. TLS is configured
  globally through `shenyu.httpclient.ssl.*` (`trustedX509Certificates`,
  `useInsecureTrustManager`, key store, handshake timeouts; see `HttpClientProperties` and
  `HttpClientFactory`). Optional `shenyu.httpclient.pool-groups` clients are configured at
  startup and selected by a rule's `poolGroup`.
- There is no per-upstream or per-Service CA trust, SNI override or hostname-verification
  setting. Because upstream URLs are endpoint IPs and ports, default TLS verification uses the
  IP rather than the Service DNS name; `preserveHost` changes only the HTTP `Host` header, not
  SNI or certificate verification.
- The controller has no `BackendTLSPolicy` or `ConfigMap` informer, no policy conflict/status
  handling, and no way to attach TLS validation metadata to a Service backend.

### 3.4 Gaps and prerequisites

1. **Policy controller**: informers and RBAC for `BackendTLSPolicy` and CA `ConfigMap`s;
   targetRef/sectionName resolution, CA reference validation, conflict resolution and status
   (`Accepted`, `ResolvedRefs`, `observedGeneration`); re-reconcile affected HTTPRoutes when a
   policy or CA changes.
2. **Per-upstream TLS context**: the HTTP client needs a way to use a per-Service trust bundle,
   SNI/hostname override and hostname verification (including optional SANs), or dynamically
   managed pool groups keyed by the resolved policy. Current SSL settings and pool groups are
   global/startup-configured.
3. **Backend metadata propagation**: carry the resolved TLS profile on the Divide upstream or
   rule/selector handle from the controller to the data plane without breaking existing
   Admin-to-gateway contracts, and document interaction with global SSL settings.
4. **Policy target scope**: start with Service targets referenced by HTTPRoute backendRefs
   (Extended); non-route Services and other kinds remain Implementation-specific/out of scope.
5. **Failure semantics**: invalid CA references must yield `ResolvedRefs=False` and 5xx at
   request time, and a removed or changed policy must take effect without stale TLS settings.

### 3.5 Decision

**Defer implementation as a separate follow-up.** BackendTLSPolicy is feasible without replacing
Divide, but it requires a new per-upstream TLS capability in the HTTP client plus policy and
ConfigMap informers. It is not a core `GATEWAY-HTTP` profile blocker. Recommended first slice
after the HTTP profile is stable: single Service targetRef with one ConfigMap CA, Core hostname
SNI/verification, conflict resolution and status; add `WellKnownCACertificates: System`,
`subjectAltNames` and rotation/`observedGeneration` coverage next.

## 4. Summary

| Capability | Decision | Main prerequisites | Conformance role |
| --- | --- | --- | --- |
| `GRPCRoute` | Defer until native gRPC core and HTTP/2 listener exist | #8184 M1+, h2c/ALPN listener, new reconciler and CRD/RBAC wiring, cross-Route tie-break (#8168) | `GATEWAY-GRPC` profile (core `GRPCRoute`) |
| `BackendTLSPolicy` | Defer as separate follow-up | BackendTLSPolicy/ConfigMap informers, per-upstream TLS context (CA/SNI/hostname), status/conflict handling | Extended feature of `GATEWAY-HTTP` |

Both remain out of scope for #8067; the support matrix records them as post-HTTP follow-ups.
