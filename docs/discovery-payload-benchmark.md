# WebSocket Discovery snapshot benchmark

This opt-in test covers the message-size and codec part of [#7832](https://github.com/apache/shenyu/issues/7832).
It compares the two Discovery representations already available to a gateway requesting initial synchronization.

## Run

Use a JDK 17 HotSpot build with thread CPU time and allocation counters enabled. From the repository root
(use `mvnw.cmd` on Windows), record the revision and JVM, then run the benchmark.

```sh
git rev-parse HEAD
java -version
./mvnw -B -ntp -pl shenyu-admin -am test \
  -Dtest=DiscoveryPayloadBenchmark -Dsurefire.failIfNoSpecifiedTests=false \
  -Dshenyu.discovery.benchmark=true -DargLine="-Xms1g -Xmx1g" \
  -Djacoco.skip=true -DskipRemoteResources=true -Dmaven.javadoc.skip=true
```

Check that Surefire ran one benchmark with zero skips. Save `shenyu-admin/target/discovery-payload.csv`
before repeating in a fresh JVM. Each run produces 64 rows. There is no timing threshold.

## What the rows represent

Each case has one namespace and one divide selector with 1,000 or 10,000 distinct upstream addresses.
Small props contain a zone, an instance number and empty metadata. Large props add 1,024 Base64 characters
per upstream from a seeded sequence. This high-entropy case tests how much the unchanged opaque props
can dominate the message. Compression depends on the redundancy of real metadata.

The test checks both representations before timing. It compares selector identity and namespace, then
checks every upstream's address, protocol, status, weight, creation timestamp used for warmup and exact props.
It also checks the management fields omitted by the compact projection, the unchanged source and a selector
with an empty upstream list. Whole-group clearing is covered separately by `DiscoveryUpstreamDataHandlerTest`.

Four warmup pairs precede eight measured pairs per case. Order alternates by round. Compare like rows by
upstream count, props and round. Report medians and variation across runs, keeping rows affected by GC.

- `json_bytes` counts UTF-8 bytes of the inner `DISCOVER_UPSTREAM` / `MYSELF` message.
  `gzip_bytes` is a separate offline gzip of that message. Both are computed once per case and format.
- `encode_ns` covers the WebSocket envelope and Gson serialization, including `DiscoverySyncPayload.from`
  for the compact case. The input is already grouped by namespace.
- `decode_ns` covers parsing the envelope, reserializing its data and decoding the typed list, mirroring
  `ShenyuWebsocketClient.applyConfig` and `DiscoveryUpstreamDataHandler.convert`. Revisit this sequence
  when the gateway codec changes.
- `*_cpu_ns` and `*_alloc_bytes` are current-thread deltas. CPU clocks can be coarse enough to report
  zero for short operations. `gc_count` is the JVM-wide change in collection count across the pair of
  encode and decode operations for that row.

No socket, outer framing, network compression, cache update or business request is measured.
These rows cannot establish end-to-end synchronization time or request p99.
