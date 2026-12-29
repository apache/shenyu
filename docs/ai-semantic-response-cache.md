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

# Opt-in AI semantic response matching

This is the semantic follow-up of
[#8049](https://github.com/apache/shenyu/issues/8049), tracked by
[#8050](https://github.com/apache/shenyu/issues/8050). It builds on the exact
response cache: a semantic hit only selects an exact cache key, and the stored
response is replayed through the same isolation and header rules. Semantic
matching never creates a second storage format and never bypasses exact-key
authorization.

## Defaults and deployment contract

Semantic matching is **disabled by default** and has its own switch, independent
of `response-cache.enabled`. Enabling semantic matching requires:

1. `shenyu.plugins.ai.proxy.response-cache.enabled=true`, so exact entries can
   be stored and replayed;
2. `shenyu.plugins.ai.proxy.embedding.enabled=true` with a reachable embedding
   endpoint; and
3. an application-owned `AiResponseCacheScopeResolver`, so every lookup is
   authorized before any embedding call.

A request reaches semantic matching only after the exact cache found it
eligible: nonstreaming, no fallback, text Chat with a supported request shape,
and a verified scope. Tool-bearing, streaming, converted and fallback requests
are never indexed or matched.

```yaml
shenyu:
  plugins:
    ai:
      proxy:
        response-cache:
          enabled: true
          ttl-seconds: 60
        embedding:
          enabled: true
          endpoint: https://api.openai.com/v1/embeddings
          api-key: ${EMBEDDING_API_KEY}
          model: text-embedding-3-small
          model-version: "2024-01"
          timeout-millis: 2000
          max-input-chars: 8192
          max-dimensions: 3072
        semantic-cache:
          enabled: true
          similarity-threshold: 0.95
          ttl-seconds: 300
          max-entries-per-scope: 1024
          max-scopes: 1024
          max-vector-dimensions: 3072
          lookup-timeout-millis: 500
          failure-mode: BYPASS
          knowledge-revision: ""
```

All limits are startup-only. Changing them requires rebuilding the application
context. Invalid values fail startup.

## Isolation model

Every index partition is keyed by the hash of all of the following values; a
lookup never compares vectors from different partitions:

- verified tenant, subject, data-access scope, policy revision and prompt
  revision from `AiResponseCacheScope`;
- matched selector and rule;
- provider and effective upstream model;
- embedding model and model version;
- the configured knowledge-base revision; and
- a request digest of the canonical original and prepared bodies with only the
  embedded user message content replaced by a placeholder, plus provider,
  client/target protocols, URI, method and normalized headers. System messages,
  earlier conversation turns and generation parameters therefore remain part of
  the partition identity: a semantic hit is only possible when every
  non-question field is equivalent.

Vectors, exact cache keys and insertion timestamps are the only stored values.
Prompts, responses, credentials and raw identity values are never retained, and
changing the embedding model, its version or the knowledge revision starts a new
partition instead of comparing incompatible vectors.

Only the last `user` message is embedded. The embedding request contains that
text and nothing else; the provider must not log it.

## Execution path

1. The exact cache computes its key and misses.
2. The last user message is embedded within `lookup-timeout-millis`.
3. The bounded index returns the most similar exact key at or above
   `similarity-threshold` in the same partition.
4. If that entry is still stored, its response is replayed exactly as an exact
   hit (including header filtering, byte limits and TTL).
5. If no entry matches, the request continues to the upstream and a successful
   response is published to the exact cache and indexed asynchronously.

A semantic lookup adds one embedding call per exact miss, and each published fill
adds another embedding call for asynchronous indexing. Operators should account
for that cost and latency when sizing `lookup-timeout-millis` and the embedding
provider.

## Failure policy

`failure-mode` decides what happens when the embedding call or index lookup
fails:

- `BYPASS` (default): serve the request from the upstream and count the failure;
- `FAIL_REQUEST`: propagate the failure through the existing proxy error
  boundary.

Indexing after a successful fill is best-effort and never changes the delivered
response.

## Telemetry

`AiExactResponseCache.semanticStats()` reports counters separate from exact
hits, misses and bypasses:

- `hits`: semantic lookups replayed from an exact entry;
- `lookupFailures`: embedding or index failures observed during a lookup; and
- `writes`: vectors submitted to the semantic index after a published fill.

These counters contain no prompt, identity or provider usage data.

## Evaluation baseline

The initial acceptance baseline is mechanism-focused and runs in CI without an
external model:

`src/test/resources/semantic-evaluation/cases.json` contains cases with
precomputed vectors for near-neighbor hits, changed facts, below-threshold
queries, threshold-boundary queries, tenant, knowledge-revision, provider,
effective-model and request-digest boundaries.
`AiSemanticCacheEvaluationTest` replays them against the real index and asserts
the expected `HIT`/`MISS` outcome.

This baseline exercises the inclusive similarity threshold and the partition
boundaries for tenant, knowledge revision, provider, effective model and request
digest. It does not prove semantic answer quality. Before enabling semantic
matching in production, run the following with the real embedding model and a
reviewed QA workload:

1. Generate vectors for the indexed and query questions with the exact model
   and version configured in production.
2. Measure false-hit rate on near-neighbor questions with changed facts and on
   questions from different tenants.
3. Measure answer correctness for semantic hits and the net latency/cost of the
   extra embedding call.
4. Keep the configured threshold at or above the level that satisfies the
   measured false-hit tolerance; disable semantic matching independently if the
   tolerance cannot be met.

## Limits

- Local, per-process index only; no distributed backend or Admin schema.
- Text Chat only, matching the exact cache's current slice.
- No SSE reconstruction, no tool calls and no agent actions.
- A gateway running trusted third-party code is still one trusted process; this
  feature is not a sandbox against malicious plugins.
