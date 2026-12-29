# Candidate-view allocation benchmark

Measures what a request pays to obtain its candidate selectors from the index.

The index buckets the tenant-scoped selectors by the value of one equality condition
and keeps everything else in a general list. A request with a keying value takes that
bucket together with the general list. The *candidate view* is the merged list of the
two, in the configuration order they had in the plugin.

The view does not depend on the request, so the index can build it once, when the index
is built, and hand the same instance to every request that carries the same keying
value. This benchmark measures the two shapes side by side:

- **`legacyView`** builds the view on every call. This is what the index did before the
  views were cached.
- **`cachedView`** obtains the view the index built. This is what it does now.

The cached side calls the production `SelectorIndex`. The legacy side is a copy of the
view construction that master had, because the production class no longer has that
path and the two have to be measured against each other. The copy is the view
construction only: the bucketing, the merge order and the iteration are the same code
on both sides, so the difference measured is the cost of building the view and nothing
else.

Both sides walk the candidates the way the production matcher does, because a request
does not stop at obtaining them.

## Making the allocation visible

A compiler that can see that the view does not escape will replace the allocation with
a scalar and report zero bytes on both sides. The candidate list is therefore written
to a static field before it is walked, so it escapes the benchmark method. This is what
the request path does: the matcher holds the candidate list while it walks it.

A `Blackhole` is not enough here. JMH enables the experimental compiler blackhole mode
by default, and the compiler still sees through it — both sides then report
`≈ 10?? B/op` and the difference disappears.

## Results

JMH 1.37, average time, nanoseconds per operation, with the GC profiler. Run:
`-f 2 -wi 3 -i 8 -r 1s -w 1s -prof gc`. Machine: Windows 11 Home China, OpenJDK
17.0.12, CPU load ~22% at start, no other workload.

| tenants | shape | ns/op | B/op |
|--------:|-------|------:|-----:|
| 50  | legacy (view built per request) | 10.405 ± 1.199 | 32.000 |
| 50  | cached (view built with the index) | 6.854 ± 0.870 | ≈ 0 |
| 500 | legacy (view built per request) | 11.005 ± 1.472 | 32.000 |
| 500 | cached (view built with the index) | 6.727 ± 0.525 | ≈ 0 |

**A request that obtained its candidates by building a view allocated 32 bytes; a
request that obtains the cached view allocates none.** The number is the same at 50 and
500 tenants, because it is the size of the view object and its iterator, not the size of
the candidate set — the view is not a copy of the candidates.

The time follows from the allocation: the cached side is about 3.5 ns faster, which is
the cost of allocating and discarding the view and its iterator.

### Validation of this run

The three checks the parent README applies were applied to this run as well, on the raw
log rather than on the summary table.

1. **No lock error.** The run completed all 16 cells, and the log contains no `ERROR`
   and no `Another JMH instance` line.
2. **Per-iteration minimum and median are close.** The gap between the 0th and the 50th
   percentile is 8.0% to 11.9% across the four entries, and none exceeds 50%.
3. **The cost behaves as the parameter says.** The cached side is flat at 6.73 to 6.85
   ns/op across 50 and 500 tenants, and the allocated bytes are 32 in both. A number
   that grew with the tenant count would mean the view was being copied.

## Scope of these numbers

- The benchmark measures the **candidate lookup only**. It does not measure the
  matcher, which is measured in the parent benchmark.
- The legacy side is a copy of the removed code path, kept here so the two shapes can
  be measured against each other. It is not used by the gateway.
- The raw JMH output of this run is not carried in this repository: it is a dump of one
  machine's runs, and it would go stale.
