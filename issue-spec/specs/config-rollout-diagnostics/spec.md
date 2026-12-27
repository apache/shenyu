# config-rollout-diagnostics

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9228

## Requirements

### Requirement: Bounded configuration lifecycle evidence in the gateway diagnostic bundle

With `shenyu.diagnostics.enabled=true`, the gateway MUST include a bounded, redacted `config-lifecycle` entry in its diagnostic bundle. Operators MUST be able to distinguish receipt, cache changes, subscriber outcomes and runtime confirmation by source and group. Recording MUST remain read-only and nonblocking.

#### Scenario: Disabled or failing diagnostics

- **WHEN** diagnostics are disabled or the recorder fails
- **THEN** disabled mode creates no store or history. A recorder failure leaves callback order, error propagation, retries, cancellation and request handling unchanged.

#### Scenario: Source coverage and activation

- **WHEN** a channel lacks a receipt hook, a group has no observations yet or the runtime cannot report activation
- **THEN** show `UNSUPPORTED` with a reason for absent capabilities and `UNKNOWN` for observations still missing. Retain file-mode callbacks without inventing a source. Only the owning runtime may confirm activation. Never derive revisions from clocks, cursors or digests.

#### Scenario: Preparation fails while the previous revision stays active

- **WHEN** a versioned test source reports receipt of 128, a rule rejection during preparation and active revision 127
- **THEN** show both revisions in the same scope with `INVALID_HANDLE`, an opaque reference and observation times. Legacy channels omit unavailable revisions.

#### Scenario: Cache writes and callback outcomes

- **WHEN** a selector write precedes a handler failure or a plugin keeps its previous defaults despite a normal return
- **THEN** show the known mutation separately from `FAILED` or `RETURNED`. Distinguish invalid input and missing handlers. Keep the latest 16 rejections with timestamps, bounded reasons and opaque references where available. Count evictions.

#### Scenario: Snapshot and batch processing

- **WHEN** an initial, scoped or guarded refresh encounters a bad row, a moved rule, failed cleanup or an explicit clear
- **THEN** count each attempted operation once. Propagate initial and scoped failures and preserve per-row isolation on guarded paths. A bulk clear creates no synthetic delete callbacks.

#### Scenario: Non-atomic cache summary

- **WHEN** the collector scans resident plugins, selectors and rules
- **THEN** include disabled rows and mark `cacheSummary` non-atomic. Preserve match settings and row order in the digest while ignoring map iteration and local ID changes. Omit it on incomplete traversal, ambiguous parentage or a detected concurrent write.

#### Scenario: Restart and redaction

- **WHEN** an operator compares archives before and after a restart
- **THEN** `diagnosticsBootId` stays stable within a context and changes with a fresh history on restart. The section exposes no raw identifiers, endpoints, payloads, wire digests, credentials, credential-derived references or exception text.

#### Scenario: Collection limits

- **WHEN** the time or byte budget runs out, or collection fails
- **THEN** the final ZIP manifest reports `SKIPPED` for no usable budget, `TRUNCATED` for partial evidence and `FAILED` for a service timeout, interruption or collector failure. Label partial counts.

#### Scenario: WebSocket initial sync

- **WHEN** a client starts a legacy or negotiated sync attempt
- **THEN** report the observed protocol, attempt and ordering where supported. Distinguish ignored frames, rejected snapshots, sequence errors and timeouts, even if no further frame arrives. An end frame cannot confirm completion while work is pending.

#### Scenario: WebSocket duplicate and replay

- **WHEN** an identical rule or selector update arrives during pending work or after a failure
- **THEN** share the original result while pending and allow replay after failure. Only confirmed success supports `DUPLICATE_AFTER_SUCCESS`. Keep partial failures visible, count no skipped callbacks and leave unobserved completion unknown.

#### Scenario: Reconnect and capacity limits

- **WHEN** a connection is replaced, a snapshot supersedes a pending update or tracking capacity is exhausted
- **THEN** keep client identities distinct even at one address. Advance the generation on reconnect and mark disconnected history stale. Late results cannot overwrite current state or recreate an evicted source. Count observation loss without delaying or cancelling work.

#### Scenario: HTTP refresh and cursor movement

- **WHEN** changed content reaches the common refresh path with an equal or older timestamp
- **THEN** show cursor movement and `UPDATED` after normal return, independently of row failures. If refresh throws after advancing, a later `UNCHANGED` response preserves that failure.

#### Scenario: Metadata retry

- **WHEN** an HTTP metadata snapshot arrives, even with an equal or older timestamp
- **THEN** report `UNCHANGED` only if the digest matches the applied snapshot and reconciliation is complete. Reconcile changed content and retry incomplete reconciliation even when the digest matches. Report `UPDATED` and cursor advancement on success. Failure preserves the applied cursor for retry. An equal or older timestamp alone does not imply `STALE`.

#### Scenario: Selector validation

- **WHEN** a selector snapshot has a foreign namespace, wholly invalid rows, mixed input or an explicit empty list
- **THEN** reject foreign and wholly invalid nonempty input before cursor movement. Count filtered rows in mixed input and preserve default namespace handling and authoritative empty cleanup.

#### Scenario: Independent HTTP sources

- **WHEN** Admins respond out of order, a group is absent or a fetch fails
- **THEN** keep observations per poller and group. Separate transport and decode failures. Missing groups and empty notifications leave previous receipts intact. Never expose content fingerprints for `APP_AUTH` or `AI_PROXY_API_KEY`.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9228#issuecomment-7871703351
