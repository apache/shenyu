# selector-index-narrowing

## Purpose

Define the behavior contract for narrowing the selector candidate set with a
configuration-time index.

The gateway resolves a request to a selector by scanning every enabled selector of the
plugin and evaluating each one's conditions. A deployment that routes by tenant
expresses that as one selector per tenant, so the cost of a request grows linearly with
the number of tenants even though a request can only ever match one tenant's bucket.

This capability specifies an opt-in index that narrows the candidate set before the
matcher runs. The index is derived from the configuration and holds no request-derived
state.

Related to https://github.com/apache/shenyu/issues/7650 , which lists candidate indexing
as a measurement-gated option.

The proposal for this capability is
https://github.com/apache/shenyu/issues/9283 .

The index narrows the candidate set, and therefore changes which selectors a request
compares. It MUST therefore preserve the winner for every configuration, and it MUST
satisfy the `opt-in-sort-first-matching` contract
(`issue-spec/specs/opt-in-sort-first-matching/spec.md`), which is a released, specified
behavior of the same matcher.

## Requirements

### Requirement: The index is opt-in and off by default

The gateway property `shenyu.selector-index-enabled` MUST be a boolean and default to
`false`. With `false`, or with the property omitted, the gateway MUST evaluate every
selector of the plugin, exactly as it does today. With `true`, the gateway MAY narrow
the candidate set with the index, and MUST then select the same winner as the
unindexed path would for the same configuration and request.

#### Scenario: The default deployment is unchanged

- **WHEN** the property is absent or false
- **THEN** the gateway evaluates every enabled selector of the plugin and the selected selector is the one the unindexed path selects

#### Scenario: An invalid deployment value

- **WHEN** the gateway starts with a value that cannot bind to a boolean
- **THEN** Spring rejects the invalid configuration during binding

#### Scenario: Enabling the index does not change the winner

- **WHEN** the property is true and a request matches a plugin's selectors
- **THEN** the gateway selects the same selector it would select with the property false, for the same configuration and the same request

### Requirement: The selector list and the index are published together

The selector configuration snapshot and the index built from it MUST be carried in one
immutable object and published in one write. A reader MUST NOT observe a selector list
paired with an index built from a different list.

The publication MUST preserve the existing object-identity behavior of
`BaseDataCache.getSelectorMap()`: a single upsert MUST mutate the same map object in
place, a batch refresh MUST replace the map object, and a clean MUST clear the same map
object in place. A batch refresh in progress MUST leave the previous map object
visible.

The index MUST be rebuilt atomically with the configuration snapshot it was built from.
There MUST be no per-request key invalidation, because the index stores no
request-derived state.

The index MUST NOT be built while the feature is disabled. A gateway that does not use
the index MUST pay nothing for it, neither on the configuration write path nor on the
request path. The index MAY be built on first use instead of at publication time, so
that the cost is paid only by a gateway that uses it.

A write MUST compute the new selector list and build the snapshot from it BEFORE it
changes the shared selector list. A failure while the snapshot is built MUST therefore
leave the published list and the published snapshot describing the same configuration.

The configuration writes MUST be serialized, so that the state a writer publishes
always describes the list it published with it. Two writers that interleave their
read-update-publish sequence would otherwise let the later publisher carry a state
that no longer describes the list it just updated: the published snapshot would fall
behind the selector list, and another writer's snapshot would be dropped entirely.

#### Scenario: A reader never sees a mixed state

- **WHEN** a configuration change publishes a new selector list and its index while a request reads the plugin's selectors
- **THEN** the request observes either the previous list with the previous index, or the new list with the new index, and never a list paired with an index built from another list

#### Scenario: A disabled index costs nothing

- **WHEN** the feature is disabled and a configuration change publishes selectors
- **THEN** no index is built for the plugin, and the publication does not pay the cost of building one

#### Scenario: Concurrent writers do not lose an update

- **WHEN** two configuration writes are in flight at the same time
- **THEN** the published selector list holds every selector both writes published, and the published snapshot holds exactly those selectors

#### Scenario: Concurrent writers do not drop another plugin's snapshot

- **WHEN** two configuration writes for different plugins are in flight at the same time
- **THEN** both plugins keep a published snapshot, and each snapshot holds exactly the selectors its own list holds

#### Scenario: A writer waits for the writer that is publishing

- **WHEN** a configuration write is in progress
- **THEN** another configuration write does not publish before the first one has, so the first one's state is not superseded by a state derived from an older read

#### Scenario: The selector map keeps its identity

- **WHEN** a single selector is upserted
- **THEN** the map returned by `getSelectorMap()` is the same object as before the upsert, and it contains the upserted selector

#### Scenario: A batch refresh replaces the map object

- **WHEN** a batch refresh publishes a plugin's selectors
- **THEN** the map returned by `getSelectorMap()` is a different object than before the refresh, and it contains the published selectors

#### Scenario: The previous map is visible during a refresh

- **WHEN** a batch refresh is in progress
- **THEN** the map returned by `getSelectorMap()` is still the previous map object

### Requirement: Only the selectors that can be partitioned are bucketed

A selector MUST be bucketed only when all of the following hold: its type is
`CUSTOM_FLOW`; its match mode is AND; it carries exactly one condition that is an
equality on one header or query parameter; and it carries no second such condition.
Every other selector MUST remain a candidate for every request.

A selector that carries two equality conditions MUST NOT be bucketed, because which of
the two conditions should key the bucket is not settled; narrowing on a guess would
route differently from the unindexed path.

#### Scenario: An OR-mode selector stays a candidate

- **WHEN** a plugin's selector set contains an OR-mode selector
- **THEN** that selector is a candidate for every request, whatever the request's discriminator value

#### Scenario: A full-flow selector stays a candidate

- **WHEN** a plugin's selector set contains a selector that is not `CUSTOM_FLOW`
- **THEN** that selector is a candidate for every request and matches without its conditions being evaluated

#### Scenario: A selector with two discriminators stays a candidate

- **WHEN** a selector constrains two different parameters with equality
- **THEN** that selector is a candidate for every request and is decided by the production matcher

#### Scenario: A non-equality condition does not key a bucket

- **WHEN** a selector constrains the keying parameter with an operator other than equality
- **THEN** that selector is not bucketed on that parameter

#### Scenario: A condition without a usable configured value does not key a bucket

- **WHEN** a selector's equality condition carries a null or blank configured value
- **THEN** that selector is not bucketed, and building the index does not fail

### Requirement: The request value keys the bucket exactly as the judge reads it

The bucket key MUST be the request's value for the keying parameter, read the way the
production parameter data reads it: the first header value untrimmed, or the first
query parameter value untrimmed. The request value MUST NOT be trimmed.

The configured value MUST be trimmed, because that is what the production equality
judge compares against.

The keying parameter MUST be the header or query parameter whose equality condition
carries the most selectors of the plugin. When no parameter qualifies, the index MUST
not narrow anything and every selector MUST remain a candidate.

Selecting the keying parameter MUST NOT cost more than a linear pass over the plugin's
selectors. A plugin with a few thousand selectors MUST NOT pay a quadratic number of
comparisons to publish one configuration change.

#### Scenario: A padded request value does not match

- **WHEN** the configured tenant value is `t1` and the request's tenant value is ` t1 `
- **THEN** the tenant's selector is not a candidate, because the production equality judge compares the request value untrimmed

#### Scenario: A padded configured value matches

- **WHEN** the configured tenant value is ` t1 ` and the request's tenant value is `t1`
- **THEN** the tenant's selector is a candidate, because the production judge trims the configured value

#### Scenario: A repeated header uses its first value

- **WHEN** the request carries the keying header more than once
- **THEN** the bucket is keyed by the first occurrence, as the production parameter data reads it

#### Scenario: A missing header behaves like an empty value

- **WHEN** the request does not carry the keying header
- **THEN** the bucket is keyed by the empty value, as the production parameter data reports it

#### Scenario: A selector set with no discriminator is not narrowed

- **WHEN** no selector of the plugin carries a qualifying equality condition
- **THEN** every selector remains a candidate for every request

### Requirement: The narrowed candidates keep the configuration order

The index MUST merge the bucket for the request's keying value and the selectors that
are not bucketed back into the order they had in the plugin's configuration. The
production matcher MUST then evaluate them in that order.

The index MUST NOT present the bucket ahead of the tenant-agnostic selectors. An exact
tie in specificity and sort retains the first encountered candidate, so the order of
the candidates decides the winner.

#### Scenario: A tie keeps the configuration order

- **WHEN** a tenant-scoped selector and a tenant-agnostic selector tie in specificity and in sort
- **THEN** the one that comes first in the plugin's configuration wins

#### Scenario: The merged order is the configuration order

- **WHEN** the bucket and the non-bucketed selectors are merged
- **THEN** the merged candidates appear in the plugin's configuration order

### Requirement: The narrowed set is used for matching only

The narrowed candidate set MUST decide which selector wins. It MUST NOT decide whether
a path-only selector cache entry may be used. The cache-eligibility check MUST
continue to consider the plugin's whole selector list, because the selector's
`matchRestful` flag and its condition list determine that, and the narrowed list may
not contain the selector the check is about.

#### Scenario: A restful selector is still not cached by path

- **WHEN** a plugin's selector list contains a restful selector and the index is on
- **THEN** the path-only selector cache does not serve that path, exactly as it does with the index off

### Requirement: The index narrows nothing a request cannot partition

An unknown keying value MUST reach only the selectors that are not bucketed. The index
MUST NOT grow with the number of distinct request values it has seen, and MUST NOT
write anything on a miss.

The index stores no request-derived state at all: it is derived from the configuration
snapshot and rebuilt with it, so it has no key cardinality to bound and no per-request
key invalidation. The candidate view of a bucket is built when the index is built and
is immutable, so a request that carries the same keying value receives the same view
instance. A request therefore allocates nothing to obtain its candidates: it stores no
per-request state, allocates no merged collection, and allocates no view.

#### Scenario: An unknown value reaches only the non-bucketed selectors

- **WHEN** a request carries a keying value that no selector configures
- **THEN** the candidates are the selectors that are not bucketed, and the request is routed by them as the unindexed path would

#### Scenario: Hostile traffic does not grow the index

- **WHEN** many requests carry distinct keying values that no selector configures
- **THEN** the index's bucket count is unchanged and the gateway allocates no per-request state for them

## Out of scope

The rule matching path is not narrowed here. Only the selector candidate set is
specified; the rule candidates, the rule ordering and the rule cache are unchanged by
this capability.

The plugin's own matching logic is not changed either. This capability narrows which
selectors are compared and leaves the comparison itself to the production matcher, so
a condition that the index does not understand keeps its current meaning.

The administration surface is not changed. The index is derived from the selector
configuration the gateway already receives, so no Admin field, no data-sync contract
and no plugin name changes with it.

The measured speedup is not a contract. The performance figures in the pull request
were measured on one machine and are evidence for the direction, not a threshold that
a future change must keep. What this specification requires is that the index
preserves the winner, and that it costs no more than the linear scan for a selector
set that cannot be partitioned.

Source: https://github.com/apache/shenyu/issues/9283
