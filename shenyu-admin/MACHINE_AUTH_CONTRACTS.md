# Machine Auth Contracts for Registration and Configuration-Sync Endpoints

Scoped machine authorization for the machine-facing admin endpoints, introduced as the
implementation of the machine-capability task (#8178). It reuses the existing
actor/action/namespace policy model (`AppAuthAccessPolicy`, Shiro permissions, the
namespace-user membership table) instead of introducing a parallel token system.

## Enforcement status per transport

| Endpoint group | Path(s) | Capability | Auth contract today | With `shenyu.admin.machine-auth.enabled=true` |
| --- | --- | --- | --- | --- |
| Client registration | `/shenyu-client/register-metadata`, `/register-uri`, `/register-apiDoc`, `/register-discoveryConfig`, `/register-mcp`, `/offline` | `system:machine:register` | Dashboard JWT via the global `statelessAuth` filter; no permission or namespace check; API-doc payloads carry no namespaceId and scope to the default namespace | Service identity (whitelist + capability) and namespace membership validated on the request thread before the Disruptor enqueue |
| Instance heartbeat | `/instance/beat` | `system:machine:heartbeat` | Dashboard JWT; no dedicated check | Same triple check before the beat is processed |
| HTTP config sync | `GET /configs/fetch`, `POST /configs/listener` | `system:machine:sync` | Dashboard JWT; `/configs/fetch` checked namespace existence only, the long-polling listener accepted a raw `namespaceId` parameter unchecked | Capability + membership checked before the config payload is returned or the request parks in long polling |
| WebSocket sync | `/websocket` (handshake) | `system:machine:sync` | Mandatory shared token (`X-Shenyu-Sync-Token`), global secret, no per-namespace scoping | A handshake carrying a valid `X-Access-Token` is validated by the machine policy (identity, enabled, clientId, signature, token version, capability, membership) and replaces the shared-token check; a handshake without one keeps the legacy shared-token check |

Disabled (the default) the policy is a no-op on every path: existing gateways and clients
continue to work unchanged. Enabled it is fail-closed: unknown callers, non-whitelisted
callers, missing capabilities, non-members and any failure resolving the membership index
are rejections.

## Policy model

`MachineAccessPolicy` requires, per call: service identity (the immutable userId whitelist
`shenyu.app-auth.lifecycle.service-user-ids` plus the capability Shiro permission), and
namespace membership (`NamespaceUserService`). The admin user bypasses capability checks on
the WebSocket handshake path only, mirroring the Shiro realm's admin bypass. Token validity
itself is never cached — the JWT signature and token version are verified live per request
(or per handshake), so a revoked credential is rejected immediately. Only the per-user
namespace membership index is cached: a bounded Caffeine cache with a short TTL
(`shenyu.admin.machine-auth.cache-ttl-seconds`, default 60) and an immutable snapshot per
user; membership mutations evict explicitly, and a failed index load denies rather than
admits. Per-frame WebSocket revalidation is deliberately avoided: the validated scope is
fixed at the handshake boundary.

## Migration plan

1. Create (or designate) the dashboard user that the clients log in with; add its immutable
   userId to `shenyu.app-auth.lifecycle.service-user-ids`.
2. Grant the machine capabilities (`system:machine:register`, `system:machine:heartbeat`,
   `system:machine:sync`) to that user's role through the admin permission UI.
3. Ensure the clients authenticate with that user (`shenyu.register.*` username/password for
   registration clients, the HTTP sync properties for config sync). WebSocket deployments can
   migrate separately: a client that sends `X-Access-Token` at the handshake needs no shared
   token once the policy accepts it.
4. Flip `shenyu.admin.machine-auth.enabled=true` and watch for denials. Denials are logged
   through the standard exception channel and fail closed; roll back by disabling the flag.
5. Shared-token WebSocket deployments remain functional with the flag on (legacy path), but
   the shared token grants no machine capability elsewhere and is scheduled for deprecation
   once all sync clients carry scoped credentials.

Dashboard credentials are never treated as unrestricted machine credentials: a caller must
be explicitly whitelisted as a service account and hold the capability for every transport
it uses.

## Performance notes

Checks run at the admin entry boundary only (interceptor/controller/handshake), behind the
opt-in flag; the data-plane forwarding path is untouched. The membership index is an O(1)
cached lookup with bounded size; no per-request scans, no per-frame checks, no global locks.
A full before/after benchmark matrix (throughput, convergence, latency, CPU, allocations on
authorized, denied and revoked workloads) is tracked as follow-up work.
