# gateway-traffic-draining

## Purpose

Define the long-lived behavior contract for runtime and shutdown gateway traffic draining with an atomic admission boundary, bounded session completion, and transport-safe expiry semantics.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9374 (design: https://github.com/apache/shenyu/issues/9375, tracking task: https://github.com/apache/shenyu/issues/7929)

## Requirements

### Requirement: Admission boundary and work accounting

When `shenyu.drain.enabled=true`, `ShenyuWebHandler.handle()` MUST enforce an atomic admission gate that checks gate state and increments in-flight work in a single atomic operation so no business request is admitted after the admission boundary closes. Requests rejected by the gate MUST receive HTTP `503` with a dedicated drain error code written directly by the gate without throwing into `GlobalErrorHandler`, MUST include `Connection: close` on HTTP/1.x responses only, and MUST NOT include `Retry-After`. Every admitted request MUST release its active handle exactly once across normal completion, error, or cancellation, and the coordinator MUST mirror only the draining flag (not request counts) to `GatewayRuntimeMetrics`. When `shenyu.drain.enabled=false`, existing behavior MUST remain unchanged.

#### Scenario: Gate closed rejects new business traffic directly

- **WHEN** the admission gate is closed and a new business request arrives at `ShenyuWebHandler`
- **THEN** the gate writes HTTP `503` with the dedicated drain error code directly (without invoking plugins or `GlobalErrorHandler`), sets `Connection: close` for HTTP/1.x only, omits `Retry-After`, and increments `rejected`

#### Scenario: Concurrent admission and gate close never leak or over-admit

- **WHEN** requests arrive concurrently with gate closure and terminate via completion, error, or client cancellation
- **THEN** every admitted request is accounted in `requested` and released exactly once, no post-boundary request executes the plugin chain, and active work reaches zero with zero counter drift

#### Scenario: Disabled feature preserves existing behavior

- **WHEN** `shenyu.drain.enabled` is `false` (default)
- **THEN** no drain coordinator is registered and request handling, error handling, and metrics behave identically to existing master

### Requirement: Drain deadline and process shutdown

An active drain operation MUST transition from `DRAINING` to `DRAINED` (`outcome=COMPLETED`) as soon as admitted in-flight work reaches zero before the deadline, cancelling the deadline timer. When the deadline expires with remaining HTTP or SSE work, the coordinator MUST signal per-handle termination (without a shared global multicast sink): uncommitted responses MUST return HTTP `504` directly (distinguishing possibly side-effecting upstream work from `503` gate rejections), while committed HTTP/SSE responses MUST terminate with a dedicated drain-expiry exception bypassed by `GlobalErrorHandler` so the transport closes the connection instead of completing cleanly. A handle MUST be counted in `expired` only upon release, and the state MUST remain `DRAINING` with `overdue=true` if any terminated handle has not yet released. `GatewayDrainLifecycle.stop()` MUST initiate a non-resumable shutdown drain (converging with any in-progress runtime drain using the earlier deadline) without blocking its lifecycle phase, delegating waiting to Spring Boot graceful shutdown, and startup MUST log a warning if the configured shutdown drain deadline is not less than `spring.lifecycle.timeout-per-shutdown-phase`.

#### Scenario: In-flight work finishes naturally before deadline

- **WHEN** all admitted HTTP and SSE requests complete before the drain deadline expires
- **THEN** the coordinator transitions to `DRAINED` with `outcome=COMPLETED`, `active=0`, `expired=0`, and cancels the pending deadline timer

#### Scenario: Deadline expires with committed SSE and uncommitted HTTP requests

- **WHEN** the drain deadline expires while an uncommitted HTTP request and a committed non-ending SSE stream are still active
- **THEN** the uncommitted request receives HTTP `504`, the committed SSE stream terminates with the dedicated exception bypassed by `GlobalErrorHandler` so the client observes connection abort rather than clean completion, and `expired` increments upon release

#### Scenario: Unreleased handle keeps state DRAINING and overdue

- **WHEN** the deadline has fired and a terminated handle has not yet completed release
- **THEN** state stays `DRAINING` with `overdue=true` and transitions to `DRAINED` (`outcome=EXPIRED`) only once active work actually reaches zero

#### Scenario: Process shutdown converges onto non-resumable drain

- **WHEN** `GatewayDrainLifecycle.stop()` runs (either from `SERVING` or during an active runtime drain)
- **THEN** drain enters or continues as non-resumable with the earlier deadline, returns without blocking the lifecycle stop phase, and rejects any subsequent `resume` with conflict

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9374#issuecomment-7960571149
- https://github.com/apache/shenyu/issues/9374#issuecomment-7960572639
