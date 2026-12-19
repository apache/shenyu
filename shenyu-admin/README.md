# ShenYu Admin API Document

You can check http://localhost:9095/swagger-ui.html to check all restful api and models.

## Client discovery registration

URI registration creates a selector-level local discovery as a fallback. If a
client subsequently registers Zookeeper, Nacos or another supported remote
discovery, Admin replaces only this automatically created fallback and clears its
local upstream observations. A committed takeover also clears the previous runtime
upstreams when the remote registry is empty. The existing handler/relation identity is preserved;
the configured discovery supplies the new upstreams after the transaction commits.

Once a remote discovery owns a selector, later URI registrations do not inject
local upstreams or overwrite the selector handle. Existing manually configured
discoveries are preserved. Registration retries use the same transaction boundary,
and the URI registration's discovery event is published only after commit.

The selector lock coordinates concurrent Admin writers without blocking unrelated
selectors during URI health checks. This prevents new duplicate initial bindings;
pre-existing duplicate relations are not automatically merged.

## Compact Discovery fields shared by WebSocket and HTTP

[DiscoverySyncPayload](src/main/java/org/apache/shenyu/admin/model/dto/DiscoverySyncPayload.java)
projects a complete runtime item for gateways that opt into `compact-v1`. Check the following
consumers before enabling either transport or changing the projection.

| Scope | Retained fields | Gateway use |
| --- | --- | --- |
| Selector | `pluginName`, `selectorId`, `selectorName` | `CommonDiscoveryUpstreamDataSubscriber` selects the plugin. `DiscoveryUpstreamKey` carries all three fields for removal. TCP also uses the selector name to refresh its upstream cache. |
| Selector | `namespaceId` | `DiscoveryUpstreamDataRefresh` includes it in the HTTP snapshot key. Divide also passes it to eligibility tracking when enabled. |
| Selector | `upstreamDataList` | Handlers receive the selector's upstreams. Keep an explicit empty list when clearing them. |
| Upstream | `protocol`, `url`, `status`, `weight` | Divide, WebSocket and gRPC build load-balancer entries. TCP compares URLs to identify removed endpoints. |
| Upstream | `dateCreated` | Divide, WebSocket and gRPC retain the creation time in their caches. `ShenyuPicker` passes the timestamp to ShenYu's load balancer when selecting a gRPC endpoint. |
| Upstream | `props` | Admin forwards the opaque string. Divide, WebSocket and gRPC read health-check settings. Divide and WebSocket also read the warmup interval. |

`AbstractLoadBalancer` uses elapsed time since creation to adjust weight during warmup.
When `dateCreated` is absent, these handlers use the current time. Dropping it from a snapshot
could restart warmup for an existing endpoint on a fresh gateway.

The compact form omits the selector's `discoveryHandlerId` and each upstream's `id`,
`dateUpdated`, `discoveryHandlerId` and repeated `namespaceId`. The built-in routing paths
above do not require those fields. Check external handlers and the fields exposed to WASM
guests through `AbstractWasmDiscoveryHandler`. Keep the full representation if any consumer
depends on an omitted field.

## Compact Discovery messages (WebSocket only)

`shenyu.sync.websocket.compact-discovery-payload` defaults to `false`. Enabling it projects
Discovery messages at the Admin-to-gateway serialization boundary.

Both Admin and each gateway must opt in. On an audited gateway, set
`shenyu.sync.websocket.compact-discovery-payload: true` to advertise
`X-Shenyu-Discovery-Payload: compact-v1` on every new connection, including reconnects
and master redirects.

Admin sends compact messages only when its own option is enabled and the authenticated
connection advertises exactly `compact-v1`. Missing or unknown capabilities receive the
legacy full payload, so both representations can coexist in one namespace. Both options
default to `false`. A new gateway also accepts full messages from an older Admin.
Initial synchronization uses the requesting connection's capability. Each required variant
is serialized at most once per namespace/event, and unused variants are not built.
Disable either side and reconnect/resynchronize to restore full messages. Configure all
Admin nodes consistently; older Admin versions do not negotiate capabilities.

This option does not change internal Admin events, cluster forwarding, HTTP polling,
registry-backed synchronization, selectors/rules, or the WebSocket envelope and initial-sync
completion protocol. No extra JSON parse/delete/serialize pass is used to build compact messages.
Periodic reconciliation still sends full snapshots, which compact-capable gateways must accept.

## Compact Discovery snapshots over HTTP

Set `shenyu.sync.http.compact-discovery-payload: true` on Admin and on each
gateway whose Discovery consumers support the fields listed above. Both settings
default to false. On every configuration fetch an opted-in gateway advertises
`X-Shenyu-Discovery-Payload: compact-v1`. An enabled Admin projects only the
Discovery group for that request. Gateways that omit the header or advertise an
unknown version receive full snapshots. Older Admins continue to send full data.

Both representations carry the same source snapshot md5 and modification time.
Long polling can therefore compare the next request against the same cache,
including after switching representation or changing Admin. A fresh fetch after
turning off either option returns the full representation.
