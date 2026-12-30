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

# Investigating a gateway configuration update

Enable the existing gateway diagnostic bundle with `shenyu.diagnostics.enabled=true`.
It is disabled by default. Restrict access to the management endpoint. Collect
`GET /actuator/diagnostics/bundle` from the affected gateway and inspect the
manifest before reading `sections/config-lifecycle.json`. The manifest describes
the final archive. A truncated entry can end in the middle of a JSON value.
A skipped or failed section gives no evidence about rollout success.

Use this section to investigate configuration synchronization. A running
gateway process can still be waiting for configuration. A successful sync
does not establish runtime readiness or the health of a business upstream.
For questions about which plugin, selector or rule would match a request,
see [route explanation work in #7922](https://github.com/apache/shenyu/issues/7922).

## Follow an update

1. Compare `diagnosticsBootId` and `startedAtEpochMs`. A new application
   context starts a separate history. Object references are opaque and
   meaningful only in their original context.
2. Inspect `sourceCoverage` and `receipts`. Match a group by its source
   reference and, for WebSocket, its connection generation. Local event IDs
   correlate synchronous callbacks to a delivery when the source is known.
   They cannot order updates across gateways or Admins. A group's
   `subscriber` counters describe operations observed during that delivery.
   Missing counters give no evidence of a callback. Check `lastSuccess`
   and `lastFailure` for earlier outcomes.
3. Inspect `subscriber.recentRejections` and the per-kind counters. For
   example, a selector can show `WRITTEN` and `HANDLER_ERROR` together.
   The cache changed before the handler failed. A `CACHE_ERROR` with
   `cached=UNKNOWN` means a cache operation failed and its effect is
   unconfirmed. The `failed` count includes `cacheErrors`. A failed bulk
   cache update increments `batchCacheErrors` separately without assigning
   the failure to individual rows. During snapshot cleanup, a removal
   callback can run before the cache changes. Check the group's `removed`
   count for confirmed deletions and `batchRemoved` for the per-kind total
   across snapshot cleanups. A normal callback return leaves runtime
   activation unconfirmed. The history holds the last
   16 failed or invalid operations. A missing handler increments `noHandler`
   without consuming a rejection slot. Check `rejectionsDropped` and
   `observationsLost`. Use `pluginRef` to group failures for a custom
   plugin within one namespace and boot. The separate `ref` identifies
   the affected object when its identity is available.
4. Consult `cacheSummary`, `plugins` and `config-digest` for additional
   context. Cache counts include disabled rows. Compare aggregate digests
   only for complete results with the same projection and scope. Concurrent
   writes and collection limits can suppress the digest. The process cache
   is shared and the snapshot is non-atomic. `partialCounts` describe rows
   visited during an incomplete scan. Missing counts do not mean an empty cache.

With a small collection budget, a partial section may contain only stage
coverage and selected failures. Check `initialSync` and `lastError` even
when no group was decoded. A missing source or row in this view cannot
establish that an update succeeded. `omittedSources` counts live sources
outside the retained window. Historical `observationsLost` can remain
positive after current observations recover and the section returns to `OK`.

## Reading transport results

- **WebSocket** records delivery and completion separately. A pending
  duplicate shares the original application. After failure a replay can
  run again. Check `initialSync` for that generation's attempt result and
  `currentConfirmation` for confirmation on the live connection. A completed
  attempt stays visible after disconnect as stale history. If frame handling
  invalidates an attempt, check `lastError`. A previous `COMPLETE` result
  can coexist with an `UNKNOWN` current confirmation. A disconnect before
  the deadline does not become a timeout later. A legacy stream has no initial
  synchronization completion signal.
- **HTTP** records each poller's decisions. Common refreshers can advance
  their cursor before a callback fails. A subsequent `UNCHANGED` response
  leaves that failure relevant. Check `phase` for decoding or refresh failures.
  When movement cannot be confirmed, `cursorReason` replaces `cursorAdvanced`.
  For a namespace-scoped plugin refresh, `UPDATED` with
  `cursorAdvanced=false` can indicate a retry of previously rejected rows.
  Check `retriedRows` for the number attempted and `retryRejectedRows` for
  those the subscriber rejected again. A failed retry leaves the cursor in
  place. Changed content may be accepted with an older timestamp.
  Metadata accepts a changed digest even with an equal or older timestamp.
  It retries incomplete reconciliation even when the digest matches.
  Selector snapshots validate namespace and rows.
  Rule snapshots advance their applied cursor only after all registered
  work succeeds. `PENDING` means this delivery still has outstanding work.
  `IN_FLIGHT` means the poll skipped a snapshot while another was applying.
  A late result updates the original attempt's history without changing
  that later poll's decision. Check `lastFailure` for a rejected attempt
  even if the same content later succeeds. For deferred rule cleanup,
  `batchRemoved` counts only original rows actually removed on completion.
  HTTP factories share refreshers and the group cache in the same JVM.
  A later factory can replace the subscriber used by an earlier poller.
  If diagnostics detect a callback in another context, the delivery shows
  `UNKNOWN` with `CONTEXT_MISMATCH` for subscriber evidence. The poller's
  decision alone cannot establish which context handled the rows.
- **Other sources** can contribute common subscriber observations, including
  file startup. Their receipt stage is unsupported.

`UNKNOWN` means an observation is missing. `UNSUPPORTED` means this path
cannot provide the evidence. A client generation cannot establish a desired
revision, preparation, activation, revision retirement or an acknowledgement.
The bundle is read-only. Continue to manage configuration through Admin.

## Investigating gRPC client retirement

With the HTTP/JSON-to-gRPC starter installed, inspect
`sections/resource-retirement.json` in the same ZIP. Start with the manifest.
Skip incomplete JSON. A missing row in a clipped section cannot establish
termination. Use `diagnosticsBootId` and `sampleSequence` to order samples
within one boot. A reconnect can retain the same clients. A restart resets
the references and history. Sections are sampled independently.

1. Find the generation by `generationRef`. An `ACTIVE` client can accept new
   calls but can still be connecting. A `RETIRING` client has stopped admission.
   `activeCalls` counts RPC leases, including a cancelled call until its
   transport releases the lease. It cannot tell you the number of people,
   stream types or holders of an entire configuration revision.
2. Compare `retirementAgeMs`, `graceMs` and `remainingGraceMs`. Each client
   keeps the grace in effect when it retired. Zero remaining grace can precede
   the first forced attempt. Check `forceAttempts`, `forceFailures`,
   `gracefulFailures` and `shutdownPending` separately. `forceExhausted`
   records whether the registry has used its last attempt. Three forced attempts
   can return normally while the channel remains open. Only observed channel
   termination produces `TERMINATED`. Age then freezes at observation time.
   A late close result can still update that generation.
3. Within the same boot, look for one matching `pluginInstanceRef` in the
   installed plugin inventory and one matching `selectorRef` in the selector
   digest. Require `observedGenerationRef` on that digest row to equal the
   resource's `generationRef`, even if a recreated selector has the same ID
   and handle. Compare `observedHandleDigest` with `handleDigest` only when both
   are present and nonempty. Both sections skip the digest for selector handles
   longer than 65,536 UTF-16 code units. This limit does not apply to rule
   handles or plugin configuration. The observed digest describes the field seen on creation.
   It cannot prove which builder options or live discovery addresses were used.
   Discovery and restore callbacks have no observed handle. A later callback
   never supplies a missing historical digest. Replacing the cached selector
   object can remove the comparison reference even when its ID is unchanged.
   A missing or ambiguous match leaves the association unverified.

The local controller and Kubernetes Ingress use the selector's ShenYu
namespace for gRPC discovery. If the gRPC selector omits it, both callbacks
use the gateway's configured ShenYu namespace. The Kubernetes resource
namespace does not identify the ShenYu configuration scope.

For example, if A shows one outstanding call 12 seconds into a 30 second grace
and B is active, A can drain for another 18 seconds. Use A's evidence for
cleanup and B's evidence for new calls. Do not assign B's current digest to A.

`coverage` distinguishes an absent source (`UNSUPPORTED`), an unavailable
observation (`UNKNOWN`), a successful sample (`AVAILABLE`, possibly empty),
incomplete tracking (`PARTIAL`) and detected ownership conflicts
(`CONTEXT_MISMATCH`). Each gateway uses only its local diagnostic source.
If ownership changes during collection or the context closes, discard the
affected sample. A later sample can still show unaffected generations.
Counts apply to observed clients only.

When space is tight, check the first rows. Retiring clients with exhausted
attempts come first, followed by those with shutdown failures, outstanding
calls and other retiring clients. Next come terminated clients with failures,
active clients and other recent terminations.

Each context tracks at most 128 active or retiring clients and reports up
to 32 terminated clients for five minutes. Expired rows disappear immediately
from new samples. The existing gRPC reaper releases the stored summaries on
its next successful sweep, even if no other client has terminated. The shared
registry keeps up to 128 pending bindings. Tracking loss (`dropped`), expired
history (`expired`) and section trimming (`partial`) have separate indicators.
Removing a selector or plugin discards its pending bindings and counts them
as dropped. Restoring a pending binding after a temporary disable does not.
These limits do not affect routing, recovery or retirement.
