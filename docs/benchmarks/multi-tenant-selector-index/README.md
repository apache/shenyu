# Multi-tenant selector index benchmark

Measures the request-matching hot path for a multi-tenant selector set and compares the
current linear scan against the configuration-time index, on the **wired** path.

The candidate view the index hands a request is measured separately, in
[`allocation-tables.md`](allocation-tables.md): what a request pays to obtain its
candidates, and what it paid before the views were cached with the index.

The indexed side calls `SelectorIndex.candidates(SelectorIndex.keyingValue(exchange))` —
the production index — and then runs the production matcher
`AbstractShenyuPlugin.matchSelector` over the result. The linear side runs the same
production matcher over the plugin's whole selector list. The only difference between
the two is the candidate set, so the timings compare the same decision rather than two
different ones.

The matcher is reached through a `MethodHandle` rather than a reflective `Method`
invocation, because the JIT inlines a method handle but not a reflective call. A
reflective call would inflate both sides equally, but the method handle keeps the
absolute numbers close to what the gateway actually pays.

## The scenario

Two selector shapes are measured.

**mixed** — the realistic multi-tenant shape. Each tenant-scoped selector matches a
tenant header *and* a path:

```
AND: [ uri match /api/** , header X-Tenant = tenant-N ]
```

The tenant-agnostic fallbacks match the path only:

```
AND: [ uri match /api/** ]
```

**pathOnly** — every selector matches the path only, with no discriminator. No index can
partition this set. This is the regression case: the index must not make the pure-path
hot path slower.

`main()` asserts, before any timing is reported, that both strategies pick the same
winner for all 12 parameter combinations, for both a known and an unknown tenant, and
that the candidate counts are what they should be:

| scenario | indexed candidates | linear candidates |
|----------|------------------:|------------------:|
| mixed, known tenant   | 2 / 11 (1 / 10 fallbacks) | 51 / 60 |
| mixed, unknown tenant | 1 / 10 | 51 / 60 |
| pathOnly               | 51 / 60 | 51 / 60 |

The pathOnly row is the important one: the index cannot partition that set, so it must
evaluate every selector, and the two columns are compared doing identical work.

## Why an index rather than a cache

A cache keyed by the tenant value has to bound its key cardinality and has to invalidate
stale winners when a competing selector changes. An index stores no request-derived state
at all: it is built once per configuration snapshot and replaces the snapshot atomically.
An unknown tenant value is a map miss that costs one lookup and writes nothing, so hostile
traffic cannot grow the structure.

## Results

JMH 1.37, average time, microseconds per operation. Run: `-f 2 -wi 3 -i 8 -r 1s -w 1s`.
Machine: Windows 11 Home China, OpenJDK 17.0.12, CPU load ~22% at start, no other
workload. The formatted tables are in `final-tables.md`. The raw JMH output of the run
these tables come from is attached to https://github.com/apache/shenyu/issues/9283 , and
is not carried in this repository: it is a dump of one machine's runs, and it would go
stale.

### Mixed scenario, known tenant (X-Tenant: tenant-0)

| tenants | fallbacks | linear scan | indexed | speedup |
|--------:|----------:|------------:|--------:|--------:|
| 50  | 1  | 16.891 ± 4.077 µs | 0.637 ± 0.050 µs | 26.5x |
| 200 | 1  | 63.548 ± 6.844 µs | 0.591 ± 0.060 µs | 107.5x |
| 500 | 1  | 153.715 ± 12.838 µs | 0.609 ± 0.059 µs | **252.5x** |
| 50  | 10 | 17.437 ± 1.895 µs | 2.556 ± 0.250 µs | 6.8x |
| 200 | 10 | 60.984 ± 4.048 µs | 2.559 ± 0.399 µs | 23.8x |
| 500 | 10 | 150.760 ± 11.102 µs | 2.549 ± 0.327 µs | **59.1x** |

### Mixed scenario, unknown tenant (X-Tenant: no-such-tenant)

| tenants | fallbacks | linear scan | indexed | speedup |
|--------:|----------:|------------:|--------:|--------:|
| 50  | 1  | 14.713 ± 2.200 µs | 0.300 ± 0.035 µs | 49.1x |
| 200 | 1  | 67.958 ± 10.049 µs | 0.296 ± 0.031 µs | 229.2x |
| 500 | 1  | 186.589 ± 22.297 µs | 0.323 ± 0.054 µs | **578.4x** |
| 50  | 10 | 18.785 ± 3.108 µs | 2.504 ± 0.385 µs | 7.5x |
| 200 | 10 | 72.859 ± 9.411 µs | 2.350 ± 0.390 µs | 31.0x |
| 500 | 10 | 155.585 ± 15.718 µs | 2.498 ± 0.429 µs | **62.3x** |

### Path-only scenario — the regression check

| tenants | fallbacks | linear scan | indexed | ratio |
|--------:|----------:|------------:|--------:|------:|
| 50  | 1  | 12.501 ± 1.970 µs | 10.901 ± 1.123 µs | 0.872 |
| 200 | 1  | 44.945 ± 5.915 µs | 42.161 ± 3.784 µs | 0.938 |
| 500 | 1  | 110.249 ± 12.286 µs | 110.887 ± 14.020 µs | 1.006 |
| 50  | 10 | 12.636 ± 0.865 µs | 13.387 ± 1.740 µs | 1.059 |
| 200 | 10 | 46.269 ± 3.683 µs | 45.521 ± 4.896 µs | 0.984 |
| 500 | 10 | 107.270 ± 7.531 µs | 114.089 ± 15.372 µs | 1.064 |

**No combination regresses meaningfully.** The ratio stays between 0.87 and 1.06, and the
error bars overlap in every cell, so this reads as "no measurable difference" rather than
as a property of the indexed path. The benchmark establishes that the index does not make
the path-only case worse; it does not establish that it makes it faster.

## What the numbers say

**The scan cost is linear in the tenant count; the indexed cost is nearly flat.** At one
fallback, 500 tenants cost 153.7 µs linearly and 0.609 µs indexed — 252x. The indexed
number is the same at 50, 200 and 500 tenants (0.637 / 0.591 / 0.609 µs), because the work
per request is the tenant's own bucket plus the fallbacks, and neither depends on how many
other tenants exist.

**The tenant-agnostic selectors are the floor, and they dominate.** The indexed cost
tracks the fallback count (0.609 µs at 1 fallback, 2.549 µs at 10, all at 500 tenants) and
is almost independent of the tenant count. The speedup therefore depends on the ratio of
bucketed to non-bucketed selectors, not on the tenant count alone:

| fallbacks | speedup at 500 tenants |
|----------:|------------------------:|
| 1  | 252.5x |
| 10 | 59.1x  |

A deployment whose selectors are mostly tenant-scoped sees the large numbers. One whose
selectors are mostly tenant-agnostic sees the small ones. **The index does not remove the
scan; it removes the part of the scan that a tenant value can partition.**

**An unknown tenant is cheaper than a known one, and the gap widens with scale.** The
indexed unknown-tenant path evaluates only the fallbacks, because the tenant bucket is
empty. At 500 tenants with one fallback: 186.6 µs linear vs 0.323 µs indexed — 578x. The
cost of a request carrying a tenant value nobody configured does not grow with the tenant
count.

**The mixed scenario is more expensive per candidate than the path-only one.** A
tenant-scoped selector carries two conditions, so each candidate costs roughly twice what
a path-only candidate costs. The index does not change this — it changes how many
candidates are evaluated.

## Validation of this run

A JMH run on this machine is only usable as evidence after three checks on the **raw log**,
not the summary table. All three were applied to this run.

1. **No lock error.** The run made progress through all 72 cells and the log contains no
   `ERROR` and no `Another JMH instance` line. `%TEMP%/jmh.lock` was removed before the
   run, because a killed JMH leaves one behind and the next invocation exits immediately
   while printing the *previous* run's buffered output.
2. **Per-iteration minimum and median are close.** Across all 72 entries the gap between
   the 0th and the 50th percentile is at most 26.7%, and **no** entry exceeds a 50% gap.
   A busy machine drags the median up while the minimum stays put, which reads as a large
   win for whichever side happens to do more work.
3. **The cost grows with the parameter.** The linear scan grows monotonically with the
   tenant count in every combination — 3.5–3.8x from 50 to 200 tenants, 2.3–2.5x from 200
   to 500. Numbers that show the scan cost almost independent of the tenant count are
   inverted or stale, not a surprising result.

### Rejected readings

Three earlier runs were discarded rather than reported, and their raw output is attached
to https://github.com/apache/shenyu/issues/9283 together with the accepted run:

- A path-only run in which the linear side read **257362.016 ± 940913.158 µs** at 50 and
  500 tenants, against 312 µs at 200 tenants. An error bar six orders of magnitude wider
  than the value is not a measurement, and the value does not grow monotonically.
- A run that exited immediately on a stale JMH lock and printed the previous run's
  buffered table.
- A run taken while the machine was busy, where the per-iteration minimum and median
  diverged.

They are listed here so that the accepted numbers are read with the three checks above
in mind, and so that a reader who has seen them elsewhere knows they were not used.

## Scope of these numbers

- The benchmark measures **selector matching only**. It does not cover rule matching,
  plugin dispatch, or the rest of the request path.
- Both strategies pay the SPI lookup in `MatchStrategyFactory.match` equally, so it is
  part of the absolute numbers but not of the difference between them.
- The fallback selectors here carry a single path condition. A fallback with more
  conditions costs more in both strategies.
- The benchmark measures the index in isolation, on top of the production matcher. It does
  **not** measure the publication path, which happens on configuration change and not on
  the request path. The publication path is covered by the unit tests instead.
- Two forks and eight iterations. The path-only ratios are dominated by that noise; the
  mixed-scenario gaps are far larger than it. These are not numbers to quote to three
  significant figures.
