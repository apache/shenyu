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
  Each selector subscriber tracks its own applied cursor. If the first
  snapshot has a foreign namespace or contains only malformed rows, the
  cursor stays unset. The next listener request includes `SELECTOR=0,0`
  so Admin can resend the group. An explicit empty list clears the group.
  Selector and rule snapshots advance their applied cursor only after all
  registered work succeeds. While work is pending or after application
  fails, the listener advertises `0,0` even if a previous cursor exists.
  Repeated application failures for the same digest double the retry delay
  from 5 seconds up to 60 seconds. The gateway keeps fetching the full
  group until it succeeds, so a persistent failure can cause repeated
  downloads. A new digest resets the delay to 5 seconds on failure.
  `PENDING` means this delivery still has outstanding work.
  `IN_FLIGHT` means the poll skipped a snapshot while another was applying.
  A late result updates the original attempt's history without changing
  that later poll's decision. Check `lastFailure` for a rejected attempt
  even if the same content later succeeds. For deferred selector and rule
  cleanup, `batchRemoved` counts only original rows actually removed on
  completion.
  HTTP factories share refreshers and the group cache in the same JVM.
  A later factory can replace the subscriber used by an earlier poller.
  If diagnostics detect a callback in another context, the delivery shows
  `UNKNOWN` with `CONTEXT_MISMATCH` for subscriber evidence. The poller's
  decision alone cannot establish which context handled the rows.
- **Other sources** can contribute common subscriber observations, including
  file startup. Their receipt stage is unsupported.

`UNKNOWN` means an observation is missing. `UNSUPPORTED` means this path
cannot provide the evidence. No production source in this change confirms
desired revisions, preparation, activation, retirement or acknowledgements.
The bundle is read-only. Continue to manage configuration through Admin.
