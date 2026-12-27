# plugin-resource-leases

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8757

## Requirements

### Requirement: Lease shared SDK resources across plugin configuration generations

An opted-in plugin MUST prepare and validate bounded, security-scoped SDK resources before activation, lease them per subscribed operation and retire them only after their final owner and lease release them, with explicit revocation and bounded asynchronous cleanup.

#### Scenario: Prepare, validate and activate

- **WHEN** an owner proposes a new configuration while its current generation serves traffic
- **THEN** prepare and validate the candidate before publishing the owner-to-resource binding. A failed candidate releases only the resources it owns. Another update, deletion or shutdown cannot resurrect a superseded candidate.

#### Scenario: Bounded admission and identity

- **WHEN** owners select the same resource or select resources with different providers, endpoints, namespaces, security scopes, TLS or credential generations, or relevant pool options
- **THEN** share only compatible identities. Account for preparing, active, retired and closing resources under a finite capacity limit. At capacity reject an ordinary replacement, keep the current binding and require resubmission. Keep credential material out of identities exposed to diagnostics.

#### Scenario: Reactive leases

- **WHEN** a request subscribes before replacement and ends by completion, error or cancellation, or starts an independently subscribed cache fill
- **THEN** acquire on subscription, retain that exact resource for the whole operation and release once on every terminal path. An admitted child operation keeps its own lease until termination. A fill that has not been admitted cannot revive a closed or revoked resource.

#### Scenario: Retirement, revocation and shutdown

- **WHEN** an owner is replaced, disabled, removed or re-enabled, a resource is explicitly revoked, or the gateway shuts down
- **THEN** stop new acquisitions under a withdrawn binding. Ordinary retirement lets existing leases finish and closes the final unreferenced resource once. Revocation reaches active subscriptions and their children. Shutdown rejects new work and accounts for in-flight preparations before disposal, with bounded close and cleanup off reactor event loops.

#### Scenario: Cleanup failure

- **WHEN** an SDK close errors or exceeds its deadline
- **THEN** expose a bounded failure outcome without claiming physical release. Count unreleased capacity conservatively, avoid blocking event loops and keep repeated revoke, retirement and shutdown idempotent.

#### Scenario: Plugin integration and compatibility

- **WHEN** a plugin opts into leases through its existing configuration handler and provider builder, or a legacy plugin continues using its current callbacks
- **THEN** keep existing plugin names, loader/catalog ownership and unadopted request paths compatible. SDK cleanup has its own lifecycle. Closing a ClassLoader does not guarantee JVM unloading or SDK resource disposal.

#### Scenario: Response cache during Redis replacement

- **WHEN** a response-cache operation is admitted against A, a validated replacement selects B, and the original operation later reads or fills
- **THEN** new subscriptions use B and admitted reads and asynchronous fills stay on A. Disabling, re-enabling, cancellation, a credential change, failed preparation and capacity rejection cannot cross-write another generation or close a still-leased client.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8757#issuecomment-7275037386
