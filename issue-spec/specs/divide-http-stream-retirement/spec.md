# divide-http-stream-retirement

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9642

## Requirements

### Requirement: Bound Divide HTTP and SSE stream retirement after configuration changes

Gateways MAY opt in with `shenyu.plugins.divide.stream-retirement.enabled=true` (default false). With the policy enabled, Divide MUST bound concurrent tracked HTTP/SSE requests per gateway instance (`max-sessions`, default 1024) and enforce a single monotonic finite `grace` from the first ordinary configuration replacement (default 30s, zero forces immediate expiry). Tracking covers requests from before upstream dispatch through response body completion. Existing request deadlines, stream idle timeouts, retry policy, circuit breaker accounting, and load-balancer attempt leases still apply.

#### Scenario: Ordinary replacement

- **WHEN** Divide plugin configuration, matched selector metadata, matched rule metadata/handle, or discovery upstream membership changes while an HTTP/SSE request is in flight
- **THEN** new admissions immediately route using the published configuration while affected in-flight requests may finish on their original upstream within the single grace interval. Identical configuration replays (including reordered JSON keys or upstream lists), invalid plugin configuration rejections, and changes in unrelated namespaces do not initiate retirement. Subsequent reloads cannot extend an active grace deadline.

#### Scenario: Explicit withdrawal

- **WHEN** a matched rule, selector, plugin namespace, or selector discovery upstream pool is deleted, disabled, or absent from a complete plugin snapshot
- **THEN** immediately cancel affected tracked requests, including streams already within grace.

#### Scenario: Terminal signals and resource cleanup

- **WHEN** a client disconnects, grace expires, a route is withdrawn, or the gateway closes
- **THEN** cancel the original upstream request without retrying or replaying committed output. Before response commitment, strip conflicting response headers and return HTTP 503. After response commitment, propagate retirement failure through GlobalErrorHandler without error alarm spam so the transport aborts instead of reporting clean EOF. Completion, errors, cancellation, and close always release tracked slots, load-balancer leases, and grace timers.

#### Scenario: Capacity, configuration, and metrics

- **WHEN** the tracked request limit is reached or startup configuration is invalid
- **THEN** reject excess admissions with HTTP 503 before upstream selection. Reject blank, negative, unparseable, or unrepresentable grace durations and non-positive max-sessions at startup. Report aggregate retiring Divide request count and nearest remaining grace in seconds without route, selector, rule, or payload labels.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9642#issuecomment-8308187589
