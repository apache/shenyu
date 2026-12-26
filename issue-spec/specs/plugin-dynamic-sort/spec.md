# plugin-dynamic-sort

## Purpose

Define the runtime plugin ordering contract for explicit anchors declared through
`ShenyuPlugin#sortAfter()` and `ShenyuPlugin#sortBefore()`, so internal plugins can follow or
precede other plugins at runtime without fixed numeric ordering or additional configuration.

## Requirements

### Requirement: Anchor sets express AND constraints

`ShenyuPlugin#sortAfter()` and `ShenyuPlugin#sortBefore()` MUST each return `Set<String>` and
default to an empty set. Empty sets and blank entries MUST NOT create anchors. A non-blank entry
creates a constraint only when its target plugin is in the enabled plugin list; entries whose
target is not enabled MUST be ignored. Every enabled entry in `sortAfter()` requires the plugin to
run after that target, and every enabled entry in `sortBefore()` requires the plugin to run before
that target. Enabled entries within each set are combined with AND, and enabled `sortAfter()` and
`sortBefore()` constraints MUST both be satisfied simultaneously.

Plugins without any enabled anchor target MUST retain the existing ordering by effective sort
(`PluginData.sort` when available, otherwise `getOrder()`) with `getOrder()` as the tie-breaker.

#### Scenario: Plugin declares multiple sortAfter targets

- **WHEN** a plugin declares multiple `sortAfter()` targets that are enabled
- **THEN** it appears after every target in the set, not merely after one of them

#### Scenario: Plugin declares multiple sortBefore targets

- **WHEN** a plugin declares multiple `sortBefore()` targets that are enabled
- **THEN** it appears before every target in the set, not merely before one of them

#### Scenario: Plugin declares both sortAfter and sortBefore

- **WHEN** a plugin declares non-empty `sortAfter()` and `sortBefore()` sets with enabled targets and the final order can satisfy both sides
- **THEN** it appears after every enabled `sortAfter()` target and before every enabled `sortBefore()` target

### Requirement: Runtime sorting inserts anchored plugins by enabled targets

The runtime sorting is done by `ShenyuPluginCatalog#sortPlugins`, when the enabled plugins are
sorted. Each plugin's non-blank target names MUST first be resolved against the enabled plugin
list; targets that are not enabled MUST be ignored. Plugins with at least one enabled target MUST
be separated from normally sorted plugins, sorted by `getOrder()`, and inserted after all of their
enabled `sortAfter()` targets or before all of their enabled `sortBefore()` targets. Anchored
plugins targeting the same plugin MUST keep their relative `getOrder()` order. Plugins with no
enabled target MUST follow normal ordering by effective sort and `getOrder()`.

Missing targets MUST NOT cause sorting to fail. Sorting MUST also remain safe when a target is
itself anchored or when anchors form a cycle.

#### Scenario: Target sort changes at runtime

- **WHEN** an anchored plugin's target changes its configured sort and the catalog re-sorts enabled plugins
- **THEN** the anchored plugin is inserted relative to the target's new runtime position

#### Scenario: Multiple plugins anchor to the same target

- **WHEN** more than one enabled plugin declares the same `sortAfter()` or `sortBefore()` target
- **THEN** they are inserted after or before that target in their `getOrder()` order

#### Scenario: Single-sided anchor has missing and enabled targets

- **WHEN** an enabled plugin declares only `sortAfter()` or only `sortBefore()` with one target absent and another target present in the enabled plugin list
- **THEN** the absent target is ignored and the plugin is placed relative to the enabled target without failing

#### Scenario: All anchor targets are absent

- **WHEN** all declared targets of an enabled plugin are absent from the enabled plugin list
- **THEN** sorting does not fail and the plugin follows normal effective-sort ordering

#### Scenario: Anchored target and cycle safety

- **WHEN** an anchor target is itself anchored or anchors form a cycle
- **THEN** sorting remains safe and does not fail solely because the anchors cannot be resolved

### Requirement: Two-sided enabled anchors fail closed

When a plugin has at least one enabled target in `sortAfter()` and at least one enabled target in
`sortBefore()`, runtime sorting MUST verify in the final order that the plugin appears after every
enabled `sortAfter()` target and before every enabled `sortBefore()` target. If any remaining
constraint is not satisfied at runtime, sorting MUST fail with an error naming the plugin. Targets
that are not enabled are ignored before this check; when either side has no enabled target, the
plugin is not checked as two-sided.

#### Scenario: Both enabled anchor constraints cannot be satisfied

- **WHEN** an enabled plugin has at least one enabled target on each side, but the final runtime order cannot place the plugin after every enabled `sortAfter()` target and before every enabled `sortBefore()` target
- **THEN** sorting fails with an error naming the plugin

#### Scenario: Two-sided anchor has a missing target

- **WHEN** a plugin declares both non-empty anchors, one declared target is absent from the enabled plugin list, and the remaining enabled targets can be satisfied
- **THEN** the absent target is ignored and the plugin is ordered by its remaining enabled anchors without failing

## Out of scope

- No plugin-specific behavior or state is defined here; plugins only declare their anchor sets and
  runtime order constraints.
- No persisted selection order, Admin configuration field or new startup property is introduced
  for anchors.
