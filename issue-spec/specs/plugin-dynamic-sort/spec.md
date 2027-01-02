<!-- issue-spec:type=SPEC id=SPEC-9437001 version=1 -->
# plugin-dynamic-sort

Implementation PR: https://github.com/apache/shenyu/pull/9440.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9437

## Purpose

Define the contract for declaring relative plugin execution order through
`sortAfter` / `sortBefore` anchors instead of maintaining a manually tuned
`sort` value that drifts as targets change. Admin owns configuration, validation
and effective-order computation for visible plugins; the gateway resolves the
remaining deferred anchors against its complete runtime plugin chain. Plugins
without admin `PluginData` may declare anchors directly through
`ShenyuPlugin.sortAfter()` / `sortBefore()`.

## Requirements

### Requirement: Mutual exclusion between manual sort and anchors

A plugin MUST either use a manually configured non-zero `sort` with empty
`sortAfter` and `sortBefore`, or use `sort = 0` with at least one non-empty
anchor set. Admin MUST reject creation or update that violates this invariant;
`sort = 0` is reserved as the anchor-driven marker and normal plugins MUST NOT
use `0` as their order.

#### Scenario: Configure anchors

- **WHEN** an admin user sets `sort = 0` and `sortAfter = ["sign"]`
- **THEN** the plugin is saved and a non-zero effective `sort` is computed and synced to the gateway

#### Scenario: Reject conflicting configuration

- **WHEN** an admin user sets `sort = 20` together with `sortBefore = ["waf"]`, or sets `sort = 0` with no anchors
- **THEN** admin rejects the request and does not persist or publish the change

### Requirement: Shared acyclic anchor resolution

`shenyu-common` MUST provide a single resolver used by both admin and gateway.
`X.sortAfter = {T}` creates edge `T -> X`; `X.sortBefore = {T}` creates edge
`X -> T`. Blank, null and absent targets are ignored.

For every plugin, `minAfter` is the maximum effective order among all its
predecessors (incoming constraint edges, including both its own `sortAfter`
targets and other plugins that declare it in `sortBefore`), and `maxBefore` is
the minimum effective order among all its successors. A computed order MUST lie
in the inclusive interval `[minAfter, maxBefore]`: the lower bound is preferred
when multiple values are valid, `maxBefore` is used when only an upper bound
exists, and the deferred fallback order is used when neither bound exists.
There MUST NOT be arithmetic `+1`/`-1` candidate assumptions. A fixed order
outside its interval, an empty interval (`minAfter > maxBefore`), a numeric
edge violation, or a cycle in `sortAfter`, `sortBefore`, or a mix of both MUST
be reported as unsatisfiable with the involved plugin names.

Effective orders may be equal. All present anchor constraints MUST still hold
in the final deterministic sequence: within an equal-order group, induced
constraint edges determine a topological sequence before declared/default
order and stable input order are used as a fallback for incomparable plugins.
The final sequence MUST be validated against every anchor edge and fail closed
if any edge is violated.

#### Scenario: Multiple present and multiple absent targets

- **WHEN** `enabledPlugins` contains `a(10), b(20), c(30)` and `x` declares `sortAfter = {a, b, d, f}` with `d, f` absent
- **THEN** `x` receives the inclusive lower bound `20` and the chain is ordered `a, b, x, c`

#### Scenario: Duplicate orders are allowed

- **WHEN** `x` and `y` declare compatible anchors with no constraint between them
- **THEN** they may receive the same effective order and the final chain still satisfies every anchor

#### Scenario: Equal orders still satisfy anchor constraints

- **WHEN** all involved plugins have the same effective order and declare `a -> p -> b` constraints
- **THEN** the deterministic sequence places `a` before `p` before `b` regardless of input order and default tie-break codes

#### Scenario: Empty interval fails closed

- **WHEN** a plugin must run after a predecessor with order `200` and before a successor with order `120`
- **THEN** resolution fails with the plugin named instead of violating either constraint

#### Scenario: Fixed order outside interval fails closed

- **WHEN** a fixed-order plugin's order is outside the inclusive interval created by its anchor constraints
- **THEN** resolution fails with the conflicting plugins named

#### Scenario: Anchors form a cycle

- **WHEN** `a.sortAfter = {b}`, `b.sortAfter = {c}`, `c.sortAfter = {a}`, or an equivalent `sortBefore` cycle is configured
- **THEN** admin rejects the configuration and names the plugins involved, and no invalid configuration is published

### Requirement: Admin gatekeeping and effective-order publication

Admin MUST validate plugins in the `plugin` and `namespace_plugin_rel` tables
using the shared resolver. For anchored plugins whose targets are all visible
to admin, admin computes the effective `sort` and publishes `PluginData` with
`sort != 0` together with `sortAfter` and `sortBefore` so the gateway can use
it directly. Admin MUST publish all affected plugins of a namespace on a change
so transitive dependents receive updated orders.

#### Scenario: Admin resolves a visible anchor chain

- **WHEN** `a(sort=10)`, `b(sort=20)` and `x(sort=0, sortAfter={a, b})` are saved in a namespace
- **THEN** the synced `PluginData` for `x` has `sort = 20` (the inclusive lower bound) and retains its anchor sets

#### Scenario: Plugin data sync carries anchors

- **WHEN** admin publishes a `PluginData` with `sortAfter` / `sortBefore`
- **THEN** every gateway sync channel delivers the fields through `PluginData`, and changes to anchors or a non-zero `sort` trigger gateway re-sorting

### Requirement: Gateway deferred resolution for admin-invisible plugins

Admin does not manage plugins without database rows (such as `global`,
`metrics`, `tracing`, `nettyHttpClient`) or dynamically uploaded extension
plugins. Such a plugin MAY declare `sortAfter()` / `sortBefore()` on its
`ShenyuPlugin` implementation; when admin `PluginData` exists for a plugin, its
anchor fields are authoritative and the interface declarations are ignored.
When an anchored plugin references a target invisible to admin, admin publishes
it with `sort = 0` and its anchors. The gateway MUST resolve anchor declarations
whenever any enabled plugin has a non-empty anchor set, including fixed-order
plugins that share an order, using the shared resolver over its complete
`enabledPlugins` chain. The catalog MUST order enabled plugins according to the
resolver's deterministic final sequence and apply resulting deferred orders via
`ShenyuPlugin.setOrder(int)` and, when `PluginData` exists, a full-field
`BaseDataCache` `PluginData` copy (preserving `enabled`, `role`, `config`,
`pluginJar` and `namespaceId`). Original declared plugin order used as a
fallback tie-break MUST be preserved across re-sorts. `orderResponseCache`
behavior remains unchanged. In gateway mode an unresolved deferred plugin MUST
fail closed; in admin pre-computation mode a plugin referencing a target not
yet present may remain deferred.

#### Scenario: Admin-invisible plugin declares its own anchors

- **WHEN** `global` has no admin `PluginData` and its `ShenyuPlugin` implementation declares `sortAfter() = ["a"]`
- **THEN** the gateway resolves `global` after `a` in the initial snapshot and applies the order via `setOrder(int)`

#### Scenario: Anchor on global

- **WHEN** `x` is published with `sort = 0` and `sortAfter = ["global"]`, and `global` exists only in the gateway chain with order `-1`
- **THEN** the gateway computes an effective order for `x` after `global` in the initial published snapshot without waiting for a subsequent event

#### Scenario: Unsatisfiable deferred anchors fail closed

- **WHEN** deferred anchors form a cycle, an empty order interval, a fixed-order conflict, or an unsatisfied final sequence in the gateway chain
- **THEN** the gateway logs an ERROR naming the plugins and fails the recomputation without publishing a new snapshot or partially mutating cached plugin data

### Requirement: Order event handling

`CommonPluginDataSubscriber` MUST NOT treat `sort = 0` as a normal sort value
for `PluginHandlerEvent(SORTED)` decisions; it MUST trigger re-resolution when
`sortAfter` / `sortBefore` change, and retain the existing sort-change trigger
for non-zero effective sorts.

#### Scenario: Anchor-only change

- **WHEN** admin updates only `sortAfter` / `sortBefore` on a deferred plugin
- **THEN** the gateway re-resolves the affected plugin order and publishes a new catalog snapshot

## Out of scope

- Interaction between `orderResponseCache` and `sortAfter = {"cache"}`.
- Dashboard frontend form changes (the frontend source is not in this repository).
- Anchors in file/local sync mode, which does not pass through admin gatekeeping.
