<!--
 Licensed to the Apache Software Foundation (ASF) under one or more
 contributor license agreements. See the NOTICE file distributed with
 this work for additional information regarding copyright ownership.
 The ASF licenses this file to You under the Apache License, Version 2.0
 (the "License"); you may not use this file except in compliance with
 the License. You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

 Unless required by applicable law or agreed to in writing, software
 distributed under the License is distributed on an "AS IS" BASIS,
 WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 See the License for the specific language governing permissions and
 limitations under the License.
-->

# Prefer a nearby eligible upstream

For a new HTTP request to a Kubernetes Service, prefer an endpoint in the gateway's zone when the current routing policy permits it and the endpoint can accept work. On local failure or saturation, continue using eligible endpoints in another zone. This opt-in design is independent of workload identity. Its acceptance workload is one Divide selector, one named HTTP/TCP Service port, two upstream Pods and a real Kubernetes API. [Evaluation issue #8074](https://github.com/apache/shenyu/issues/8074) · [Reproduce the experiment](README.md)

## Baseline and data ownership

At `ea93a352d29f`, the Kubernetes controller consumes Core/v1 Endpoints. The Ingress reconciler and HTTPRoute handler both use `V1Endpoints`. Production EndpointSlice discovery, deletion, resynchronization and HTTPRoute reconciliation have separate owners. The experiment supplies discovery.k8s.io/v1 EndpointSlices directly and composes with the merged Divide eligibility and sticky-session contracts. [Ingress reconciler](https://github.com/apache/shenyu/blob/ea93a352d29fd217618ec431455c513c1b7ea515/shenyu-kubernetes-controller/src/main/java/org/apache/shenyu/k8s/reconciler/EndpointsReconciler.java) · [HTTPRoute handler](https://github.com/apache/shenyu/blob/ea93a352d29fd217618ec431455c513c1b7ea515/shenyu-kubernetes-controller/src/main/java/org/apache/shenyu/k8s/reconciler/HttpRouteEndpointsHandler.java) · [Discovery #8068](https://github.com/apache/shenyu/issues/8068) · [HTTPRoute #8166](https://github.com/apache/shenyu/issues/8166) · [Eligibility #8746](https://github.com/apache/shenyu/pull/8746) · [Sticky routing #8098](https://github.com/apache/shenyu/pull/8098)

| Input | Owner and interpretation |
| --- | --- |
| Service and endpoints | A namespace-scoped discovery reader reads the Service UID, named port and all slices for that Service. Check namespace, owner kind/UID, service-name label, authorized manager, address family and TCP port. Only an operator-authorized controller may write those objects. A manager label alone is self-asserted. Keep clusters and Service generations separate, including after deletion and recreation with the same name. |
| Destination zone | Read `endpoints[].zone` from accepted slices. An endpoint zone describes its location. Kubernetes `hints.forZones` describes intended consumers and may recommend a different zone. The first design uses the endpoint zone. The same target in multiple slices counts once. Conflicting zones remove its preference, while a fresh explicit exclusion on either record prevents selection. [EndpointSlice fields](https://kubernetes.io/docs/reference/kubernetes-api/discovery/endpoint-slice-v1/) |
| Gateway zone | Derive the gateway's own zone from its scheduled Node's operator-controlled `topology.kubernetes.io/zone`, or a trusted deployment projection of that value. Request headers, query strings and upstream self-registration have no authority to set it. |
| Admission and capacity | Discovery readiness, draining, positive weight, configured canary partition, local health and existing sticky state keep their current owners. Accept saturation only from trusted gateway-side capacity observations for the same backend generation. Each fixture backend has one concurrent HTTP work slot. An in-flight request to `/hold` occupies the slot, `/capacity` reports whether it is busy, and `/release` allows that request to finish. The operator supplies these endpoints inside the fixture network. A production signal, thresholds, sample expiry and hysteresis require deployment-specific validation. |

## Selection for one request

1. Start with the candidate partition selected by the existing route, namespace and canary rules. Apply the current eligibility and health decisions. Exclude overloaded candidates before comparing zones. A terminating endpoint receives no new requests under this profile. The prototype treats explicit `ready=false` or `serving=false` as ineligible. Missing condition values follow the Kubernetes defaults for this experiment. Production must define handling for Services that deliberately publish unready addresses. [Kubernetes endpoint conditions](https://kubernetes.io/docs/concepts/services-networking/endpoint-slices/)
2. Resolve a sticky binding against the admitted pool. Keep a valid remote binding. If a strict binding can no longer be used, preserve its existing failure behavior. Where the configured affinity policy permits rebinding, select again inside the same partition. No fallback promotes an endpoint from a different canary or namespace.
3. Prefer admitted endpoints with a matching zone. When there is no local candidate, pass the remaining admitted pool to the configured load balancer with its original weights and ordering contract. Missing or stale topology removes the preference. If authoritative membership itself is stale or absent, apply the discovery owner's admission policy. Cached topology cannot resurrect an endpoint excluded by that policy.
4. Snapshot selection inputs for the attempt. A subsequent refresh affects new selections. The existing transport owns open calls, cancellation and retry eligibility. Disabling the preference restores ordinary admission and load balancing on the next selection.

The bounded prototype takes at most 16 slices, 64 candidate addresses and 64 discovered address entries and permits a topology snapshot age of 0–15 seconds. Older or future-dated snapshots cannot provide a local preference. The fixture picks one candidate to issue a real HTTP request. Production would pass the selected pool to the existing load balancer. A production capacity threshold requires a workload measurement. [Candidate evaluator](topology.py) · [Master routing adapter](MasterRouting.java)

## Failure matrix

| Condition | Decision and observable result |
| --- | --- |
| Healthy local and remote in the same partition | Select local A. Its HTTP response identifies backend A. |
| Local marked unready or local zone unavailable | Select admitted remote B. A fresh withdrawal applies before locality. |
| A overloaded | Route to B even with a valid local zone. Both overloaded produces an empty pool and no upstream dispatch. |
| Only B belongs to the current canary partition | Select B. A local endpoint in a different partition cannot receive this traffic. |
| Valid sticky endpoint is remote | Keep B. For a strict binding to unavailable A, emit an empty pool. With rebinding enabled, marking the bound local endpoint as terminating routes the next request to B. |
| Zone information missing or overlay stale | Preserve the base pool. The fixture supplies B first to make the absence of a local preference observable. A stale zone overlay cannot restore a local endpoint excluded by current membership or health. |
| Duplicate slices, wrong owner, stale Service UID or watch restart | Discard invalid ownership records. Deduplicate normalized address/family/port identities. Drop ambiguous locality. For production, re-list atomically after an expired watch resource version and associate the replacement with the current Service UID. Reconciliation across reconnects is an integration gate. |

## Release decision

Run the routing scenario in the disposable cluster. Inspect `kubectl -n shenyu-8074-routing get endpointslices -l kubernetes.io/service-name=orders -o yaml`, compare endpoints/conditions/zones to the named backend returned per case, and inspect the Node zone with `kubectl get nodes -L topology.kubernetes.io/zone`. Use the kubeconfig created for this run. The fixture operator creates a controlled EndpointSlice with two real Pod addresses and synthetic zones on one Node. All 13 final scenarios passed. The runner observes the backend work slots, passes the candidates to the Java routing adapter and dispatches to a real backend for every nonempty result. Physical cross-zone cost, latency and spare capacity require a multi-zone deployment. [Routing scenarios](routing_fixture.py) · [Prototype runner](verify.py)

**Production enablement remains gated** on the discovery owner publishing complete, scoped snapshots, a verified source-zone path and representative load tests with unequal zone capacity. Require watch loss/re-list, address churn, terminating/dual-stack peers, strict and rebinding affinity, and bounded freshness under load. Exercise loss and recovery of a real zone without exceeding remote capacity. Establish bounded decision counters for local, remote fallback, affinity and no candidate. Keep endpoint addresses and request identifiers out of metric labels. Admission, monitoring and operator rollback must work with locality disabled and with workload identity absent.
