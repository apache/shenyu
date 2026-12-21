# registration-lease

## Purpose

Define the behavior contract of the opt-in server-issued registration lease (`registration-lease-v1`) that the Admin grants to the business instances it tracks through the `/instance/beat` endpoint.

The endpoint proves instance liveness by timestamping the last received beat, but nothing about that liveness is explicit: the response is a bare `success` marker, the offline and delete thresholds are constants inside the liveness check, no lease identity ties a beat to a negotiated agreement, and nothing tells the client when its instance will be considered gone or at which cadence it should renew. The lease makes that agreement explicit and server-owned: the Admin answers a capability-aware beat with the lease identity, the decided heartbeat interval and the absolute epoch-millis deadline after which the instance is marked offline.

Two properties are load-bearing. A rejected beat MUST leave no trace: it creates or rewrites no lease record and it does not refresh the liveness timestamp, so a client that lost its lease cannot keep its instance alive without re-registering. And an Admin that does not offer the capability MUST answer exactly as it answered before, so an upgraded client that negotiates eagerly does not drive an immediate re-registration loop against a legacy Admin.

This capability is delivered by pull request #8363 and continues the operational work requested by https://github.com/apache/shenyu/issues/8039 , which is the task issue that asks for server-issued registration leases and heartbeat expiry semantics for business instances, under the registration contract family of https://github.com/apache/shenyu/issues/8038 .

This capability is covered by the registration lease planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/9297
- Design: https://github.com/apache/shenyu/issues/9298
- Implement: https://github.com/apache/shenyu/issues/9299
- SPEC: `SPEC-9297001`
- TASK: `TASK-9299001`

## Requirements

### Requirement: Issue an opt-in server-issued registration lease and keep a rejected beat free of lease and liveness side effects

The lease MUST be opt-in on both sides. The Admin switch is `shenyu.register.lease.enabled` and the client switch is `registrationLease=true`. With either side off, the gateway MUST behave exactly as it behaved before this capability existed, including the plain-text response of the beat endpoint.

An enabled Admin MUST advertise the capability `registration-lease-v1` in the `X-Shenyu-Register-Capabilities` response header of every registration endpoint. A capability-aware client MUST present the capability in its request header and MAY add the two optional fields `leaseId` and `proposedIntervalSeconds` to the beat payload; a client that presents no capability header MUST receive the byte-identical legacy plain-text response, `success` or `parameter error`.

A capability-aware beat MUST be answered with the JSON document `{code, leaseId, intervalSeconds, expiryDeadlineMs, message}`, where `code` is one of `OK`, `STALE_LEASE`, `EXPIRED`, `INVALID_REQUEST` and `LEASE_NOT_ENABLED`. The Admin MUST decide the interval: a client proposal, or the configured default when the client proposes none, MUST be clamped into the configured minimum and maximum bounds, and the expiry deadline MUST be the server receipt time plus the expiry factor times the decided interval.

A beat that presents the lease id of the live lease of that instance MUST renew it. The new deadline MUST be the maximum of the previous deadline and the freshly computed one, so that a duplicate, delayed or replayed beat is idempotent and can never push the deadline past the last server receipt. A beat that presents a blank lease id MUST attach to the current lease of that instance without resetting its deadline; if that lease has expired, the blank beat MUST grant a fresh lease.

A beat that presents an unknown lease id MUST be rejected with `STALE_LEASE` and MUST NOT create or rewrite any lease record: on an empty state no record is created, and on a running lease the record and its deadline survive. A renewal of an already expired lease MUST be rejected with `EXPIRED` and MUST leave the record and its deadline unchanged. A rejected beat MUST NOT refresh the liveness timestamp of the instance, so a client that lost its lease cannot keep its instance alive without re-registering. A beat with an incomplete identity MUST be rejected with `INVALID_REQUEST`.

When the lease is disabled on the Admin, a capability-aware beat MUST be processed with the legacy v1 semantics and MUST be answered with the legacy success marker, so that the client keeps the v1 heartbeat cadence instead of an immediate re-registration loop.

The lease state MUST live only in the memory of the Admin that owns the liveness checks. An Admin restart therefore invalidates every outstanding lease, and the clients MUST recover by re-registering, which is the same path an expired lease takes. The lease MUST NOT be persisted.

The following are outside this capability and MUST NOT be claimed by it: the liveness of a fenced business address, which is owned by the boot-session fencing; the membership and the expiry of an instance registered through an external registry such as Nacos, etcd or ZooKeeper; a lease state shared by several Admins; and a graceful offline or release path, which remains an open acceptance item of #8039 and has to be scoped out with the maintainer in the issue.

## Scenarios

#### Scenario: Neither opt-in layer is enabled

- **WHEN** the Admin switch `shenyu.register.lease.enabled` is off, or the client switch `registrationLease` is off
- **THEN** no lease capability is advertised
- **AND** the beat endpoint keeps the exact legacy v1 behavior
- **AND** the client keeps the exact legacy v1 wire, with no capability header and no lease payload field

#### Scenario: The Admin advertises the capability

- **WHEN** the lease is enabled on the Admin
- **THEN** every registration endpoint answers with the `X-Shenyu-Register-Capabilities` response header that contains `registration-lease-v1`

#### Scenario: The first beat grants a lease

- **WHEN** an instance sends a beat with a blank lease id and no lease exists for it
- **THEN** the Admin grants a lease and answers `OK` with the lease id, the decided interval and the expiry deadline
- **AND** the expiry deadline equals the server receipt time plus the expiry factor times the decided interval
- **AND** the liveness timestamp of the instance is refreshed

#### Scenario: The client proposes an interval

- **WHEN** a beat carries a proposed interval inside the configured bounds
- **THEN** the decided interval is the proposed one
- **AND** a proposal below the configured minimum or above the configured maximum is clamped to the corresponding bound
- **AND** a beat without a proposal receives the configured default interval

#### Scenario: A renewal is idempotent and monotonic

- **WHEN** a beat presents the lease id of the live lease of that instance
- **THEN** the new deadline is the maximum of the previous deadline and the server receipt time plus the expiry factor times the decided interval
- **AND** a duplicate, delayed or replayed beat with the same lease id never pushes the deadline past the last server receipt

#### Scenario: A beat presents an unknown lease id

- **WHEN** a beat presents a lease id that is unknown to the Admin
- **THEN** the Admin answers `STALE_LEASE`
- **AND** it creates no lease record when no lease exists for the instance
- **AND** it keeps the running lease and its deadline when a live lease exists
- **AND** it does not refresh the liveness timestamp of the instance

#### Scenario: A renewal of an expired lease

- **WHEN** a beat presents the lease id of a lease whose deadline has already passed
- **THEN** the Admin answers `EXPIRED`
- **AND** it keeps the record and its deadline unchanged
- **AND** it does not refresh the liveness timestamp of the instance

#### Scenario: A re-registration attaches to a live lease

- **WHEN** a beat carries a blank lease id and the instance still holds a live lease
- **THEN** the Admin attaches the beat to that lease
- **AND** it does not reset the deadline of the lease

#### Scenario: A re-registration recovers an expired lease

- **WHEN** a beat carries a blank lease id and the lease of the instance has expired
- **THEN** the Admin grants a fresh lease and answers `OK`
- **AND** the fresh deadline is computed from the server receipt time of that beat

#### Scenario: The lease is disabled on the Admin

- **WHEN** a capability-aware beat reaches an Admin on which the lease is disabled
- **THEN** the Admin processes the beat with the legacy v1 semantics
- **AND** it answers the legacy success marker instead of a lease document
- **AND** the client keeps the v1 heartbeat cadence instead of an immediate re-registration loop

#### Scenario: A legacy client beats the endpoint

- **WHEN** a beat presents no capability header
- **THEN** the response is the byte-identical legacy plain-text response, `success` or `parameter error`
- **AND** no lease record is created or consulted

#### Scenario: The beat identity is incomplete

- **WHEN** a capability-aware beat carries an incomplete identity
- **THEN** the Admin answers `INVALID_REQUEST`
- **AND** no lease record is created and the liveness timestamp is not refreshed

#### Scenario: The instance is fenced

- **WHEN** a capability-aware beat belongs to a business address owned by the boot-session fencing
- **THEN** the fencing short-circuit applies and the beat is not leased

#### Scenario: The lease state lives in memory only

- **WHEN** the Admin that owns the liveness checks restarts
- **THEN** every outstanding lease is invalidated
- **AND** the clients recover by re-registering, which is the same path an expired lease takes
- **AND** no lease state is persisted

#### Scenario: The instance goes offline at the lease deadline

- **WHEN** the lease of an instance is not renewed before its deadline
- **THEN** the instance is marked offline at the deadline and not before it
- **AND** an instance without a lease keeps the legacy heartbeat timeout as its offline deadline

## Related Planning Artifacts

- Proposal issue: https://github.com/apache/shenyu/issues/9297
- Design issue: https://github.com/apache/shenyu/issues/9298
- Implement issue: https://github.com/apache/shenyu/issues/9299
- Confirmed SPEC: `SPEC-9297001`
- Covering TASK: `TASK-9299001`
- Delivery pull request: https://github.com/apache/shenyu/pull/8363
- Task issue: https://github.com/apache/shenyu/issues/8039
- Parent issue: https://github.com/apache/shenyu/issues/8038
- Operator-facing contract: `shenyu-register-center/REGISTRATION_LEASE.md`
