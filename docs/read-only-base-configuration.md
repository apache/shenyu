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

# Read-only base configuration: first adoption slice

This implements the **BaseDataCache matching-configuration slice** of
[issue 8223](https://github.com/apache/shenyu/issues/8223). It is not full
immutability for all gateway caches, transactional configuration activation, or
a security sandbox for untrusted Java code.

## Contract and ownership

Synchronization owns mutable `PluginData`, `SelectorData`, `RuleData` and
`ConditionData` objects. Normal `BaseDataCache` publication methods retain the
legacy mutable references and separately publish frozen copies. Copies are made
on update, not during ordinary configuration lookup. The copy includes current
and previous condition lists and their elements. Strings and boxed scalar values
are immutable; untouched published entries are reused across bucket changes.

`BaseDataCache.getInstance().readOnly()` is the adopted read contract. Lookup
returns the already-published object/list or null; it does not deep-copy,
serialize, recompute fingerprints or lock readers. Map getters return prebuilt
unmodifiable views: entries, values, lists and condition elements cannot be used
to write back into publication state. They are **views of one backing-map
generation**, not a pinned transaction over plugins, selectors and rules. A held
DTO or bucket remains unchanged; map membership can change on incremental writes.
Batch map replacement leaves old views pointing at their old generation.

`DtoSnapshots.freeze(...)` creates the same standard concrete DTO class, not a
subclass with different equality. Frozen and mutable equal-valued objects retain
symmetric equals/hashCode behavior. Every supported setter, including base and
fluent RuleData overrides, rejects changes on a frozen snapshot. `frozen()` is a
non-bean accessor; the internal transient flag is not a wire configuration field.
Gson/Jackson round trips produce ordinary mutable build DTOs. Unknown subclasses
are not silently projected or treated as immutable: `DtoSnapshots.freeze(...)`
rejects unsupported concrete classes. `BaseDataCache` treats a custom concrete
`PluginData`, `SelectorData` or `RuleData` subclass as legacy-only: the existing
legacy publication path accepts it unchanged, while the read-only channel does
not publish the subclass instance. Replacing a standard value with a custom
subclass removes that key from the published channel, including the rules of a
removed selector. Key-based removals also remove an earlier frozen standard
value even when the removal DTO has a custom class. A standard DTO whose nested condition lists
contain an unsupported subclass is rejected without changing either channel.
Extensions that want the read-only contract must publish standard DTOs after
mapping any subclass-specific state.

Writers serialize the paired legacy/published updates so concurrent publication
calls cannot leave the two channels in opposite update orders. This is a local
writer-only monitor, not a request lock, distributed revision protocol or atomic
multi-object activation. One publication method returning establishes its own
updates; it does not pin a whole request to one configuration revision.

## Adoption and legacy compatibility

`AbstractShenyuPlugin.useReadOnlyConfiguration()` defaults to false. Existing
plugins and external subclasses retain the existing getter signatures, mutable
build DTOs and `doExecute(exchange, chain, selector, rule)` signature. A plugin
opts in by overriding that method to return true. Its enabled check, selector and
rule matching, match-cache values and `doExecute` parameters then use the frozen
base configuration. It must treat those shared parameters as read-only and keep
request-specific overrides in request-owned variables or objects.

Divide is the first built-in adopter. Its `continued=false` default rule remains
a newly created request-owned object, as before; modifying that object does not
mutate any published rule. Negative match sentinels are frozen and reused. Derived
matches use a separate read-only channel: a mutable value submitted to that
channel is rejected, never copied on a cache-hit path. Existing subscriber
invalidation methods invalidate both channels, including dangling IDs and
negative entries. The existing matching algorithm, ordering, specificity and TTL
remain in use.

Legacy `getPluginMap()`, `getSelectorMap()`, `getRuleMap()` and match-cache map
getters still expose the legacy storage. **Writing these maps or mutating their
DTOs does not update the frozen channel.** This isolation is intentional. Use the
normal publication and subscriber APIs for configuration changes; do not mutate
a live getter and expect every plugin to observe it. The gateway still receives
configuration through existing synchronization; it does not read the Admin DB.

### Consumer inventory for this slice

| Consumer / storage | Behavior |
| --- | --- |
| CommonPluginDataSubscriber cache/refresh/remove/clean operations | Publish or remove both base channels; handler callbacks retain their original mutable DTOs |
| AbstractShenyuPlugin legacy subclasses | Existing mutable base and match-cache path |
| DividePlugin base matching | Explicitly adopts frozen Plugin/Selector/Rule/Condition values |
| LocalPluginController / Admin / Kubernetes DTO builders | Mutable build DTOs; publish through existing APIs |
| MatchDataCache legacy map getters | Legacy only; cannot inject a mutable object into adopted hits |
| MetaDataCache and metadata consumers | **Not migrated; remain legacy mutable** |
| CommonHandleCache, including DivideRuleHandle and nested canary/sticky configuration | **Not migrated; remain legacy mutable** |
| UpstreamCacheManager health, counters, inflight, lag and circuit-breaker state | Intentionally live and mutable; not frozen |

Accordingly, this PR does **not** claim that every effective Divide setting or
all gateway configuration is immutable. In particular, a trusted plugin holding
a parsed handle or metadata reference can still mutate that separate legacy
state. The migration boundary is explicit rather than hidden behind an
unmodifiable outer Map.

## Consistency limits and related work

[Issue 8060](https://github.com/apache/shenyu/issues/8060) owns multi-object
transactional publication. [Issue 8061](https://github.com/apache/shenyu/issues/8061)
owns resource leases. This slice adds neither a revision manifest nor per-request
leases, and retains no history indexed by requests. Old DTOs remain alive only
while a reader or an existing bounded derived cache retains them.

Both channels use `matchPluginName()` for configuration, cached matches and
negative entries. The legacy path keeps [selector-scoped rule keys](https://github.com/apache/shenyu/pull/8103)
and [generation-keyed matches](https://github.com/apache/shenyu/pull/9491).
The published cache keys by plugin and path. A rule entry therefore requires
both selector and rule candidates to be path-determined. Each frozen selector
snapshot records that decision for its full selector list at publication. Both
selector and rule refills reuse it even if the index narrows the candidates.
Legacy snapshots recheck their mutable selectors on demand. Rule eligibility
still uses the current rule bucket.

Each request captures the current published match-cache holder before reading
its candidate lists,
and uses that same holder for cache reads and stores. Publication installs its
new configuration before retiring the holder; normal match-cache invalidation
also retires it. A later request captures the new empty holder, so adding or
enabling a better candidate cannot leave an older warm hit visible until TTL.

Conditional stores still check frozen values and candidate-list identity. They
take no publication monitor. A write racing retirement can reach only the old
holder, which later requests cannot read. Retirement is deliberately global: it
can discard unrelated opted-in plugins' warm matches as well. The legacy cache
keeps its existing ID-specific invalidation and generation keys. Retired holders
are not linked from the active cache and can be reclaimed when in-flight matching
or an explicitly retained capture releases them; no history of candidate lists
is attached to cache entries.

## Cost and acceptance status

This compatibility period deliberately retains both the mutable and frozen
versions. Update cost includes copying the changed DTO and nested conditions,
maintaining the second index, and sorting the affected bucket; batch refreshes
retain the existing once-per-bucket sorting approach. Unchanged frozen elements
are reused, but full-map batch replacement still allocates a new index as the
legacy algorithm already does. A retired view may be retained by application
code; there is no automatic history or new request lease. The derived cache has
the existing configurable capacity/TTL independently for each channel.

Ordinary reads must remain reference lookups and bounded existing matching, with
no configuration deep copy, whole-map reconstruction, serialization, remote call
or global read lock. The extra index and publication allocation are **not free**;
measurement must report update allocations/convergence and peak/retained memory
as well as steady-state forwarding.

The [CPU-pinned comparison](benchmarks/divide-gateway/config-views-pinned.md)
separated the gateway, client and upstream on four virtual CPUs. At 2,500
requests/s, median observed rates were 2,499.38 → 2,498.43/s, but scheduled p99
rose from 278.75 to 513.36 ms. Small warm-hit bursts had higher body p99 in all
four pairs with the default JVM processor count, but only two of four in a
longer-warmup control. The measurements do not establish tail parity, so the
performance gate remains open.

For 16,384 rules, the optimized gateway retained 31.894–32.945 MiB across the
fixed-key GC checkpoints through 12,800 replacements per run, versus
28.497–28.823 MiB upstream. In the 1,000/s matrix, median allocation on the update
worker rose from 117.25 to 232.75 KiB per 32 large-profile replacements. These
are observed costs, not bounds for arbitrary configuration sizes. The earlier
[selector snapshot retest](benchmarks/divide-gateway/config-views-eligibility.md)
measured 26.6% lower allocation per request under cache churn than the previous
PR version, not than upstream.

The historical [Divide HTTP comparison](benchmarks/divide-gateway/config-views-results.md)
and [raw samples](benchmarks/divide-gateway/config-views-results.csv) cover
matched requests, selector misses and warm cache hits against `befaa1b92d`.
At 500 offered requests/s both variants returned all expected responses and
observed the final rule version after every 32-update burst. Steady forwarding
showed no consistent slowdown at that rate. For 16,384 rules, median setup
allocation rose from 55.05 to 97.14 MiB and median post-load retained heap
from 29.28 to 32.95 MiB. The small selector-miss workload had higher p95 during
updates. Three repeats per case at one rate leave uncertainty about that effect
and saturation throughput. See the [runner instructions](benchmarks/divide-gateway/README-config-views.md)
for the exact workload and how to vary it. These measurements predate the
retired-holder implementation and do not validate its hot path.
