# websocket-slow-consumer

> STATUS: DRAFT. Not confirmed. Confirmation requires review of Design
> issue #8938 and the coordination agreement with #8513 recorded there.

## Purpose

Define the behavior contract for bounded slow-consumer protection on
proxied WebSocket relays: per-direction pending-data limits, a write-stall
limit, and session-owned termination with exactly one terminal outcome.

Proposal Issue:
- https://github.com/apache/shenyu/issues/8543

Design Issue:
- https://github.com/apache/shenyu/issues/8938

## Requirements

### Requirement: Per-direction pending bounds

A WebSocket session whose rule enables slow-consumer protection MUST bound
the pending payload bytes and the pending message count separately in each
relay direction, covering data already handed to the transport. A message is
always accepted when nothing else is pending in that direction, so the hard
bound is the configured byte budget plus one message of at most the
side's size limit. Application messages MUST NOT be dropped or replayed;
message content, type and order are preserved.

#### Scenario: Pending bytes exceed the budget

- **WHEN** the pending payload in one direction exceeds the configured
  byte budget and the write stall limit expires with no write progress
- **THEN** the session is closed with a valid close code and one terminal
  outcome is recorded

#### Scenario: Large message with an empty direction

- **WHEN** a message of up to the side's size limit arrives while nothing
  else is pending in that direction
- **THEN** the message is accepted even when it exceeds the byte budget

### Requirement: Write-stall termination

The gateway MUST close a session when its writes make no progress for the
configured stall time while data is pending. Idle sessions and short bursts
of pressure MUST NOT be closed. Because a stalled peer may never read a
close frame, cleanup MUST apply a bounded forced close after attempting the
valid close frame.

#### Scenario: Stalled reader

- **WHEN** the downstream reader stops consuming and pending data stays
  above zero past the write-stall limit
- **THEN** the gateway attempts a valid close and, after the bounded grace
  period, forces the connection closed

#### Scenario: Healthy session under brief pressure

- **WHEN** pending data briefly exceeds limits but write progress resumes
  before the stall limit
- **THEN** the session is not closed

### Requirement: Confirmed transport decision (option A)

When protection is enabled, the relay MUST require Reactor Netty on both
sides and MUST close an unsupported downstream session with status 1011
before connecting upstream, logging one warning and recording one terminal
metric. When protection is disabled, existing behavior on all transports is
unchanged.

#### Scenario: Unsupported transport with protection on

- **WHEN** a handshake arrives whose downstream side is not Reactor Netty
  and the matched rule enables protection
- **THEN** the downstream session is closed with 1011 before any upstream
  connection is attempted

### Requirement: Session-owned lifecycle and single terminal outcome

Relay sends, close propagation, timers and retained buffers MUST be tied to
the real session lifetime. Each retained buffer MUST be released exactly
once across completion, error and cancellation, and a buffer already handed
to the transport MUST NOT be released again by cleanup. Exactly one terminal
outcome (protection close, peer close, error, shutdown) MUST be recorded per
session even when terminal events race.

#### Scenario: Simultaneous peer close and protection close

- **WHEN** the peer closes while the write-stall limit expires in the same
  instant
- **THEN** exactly one terminal outcome is recorded and every retained
  buffer is released exactly once

### Requirement: Validated, backward-compatible rule fields

Protection defaults to off. When enabled, every limit MUST be finite and
positive; Admin MUST reject invalid values and the gateway MUST ignore an
invalid update while keeping the previous cached policy. Each session takes
one immutable policy snapshot at start; rule updates affect new sessions
only. Existing rule JSON and existing open sessions keep current behavior.

#### Scenario: Invalid rule update

- **WHEN** a rule update carries a non-positive limit while protection is
  enabled
- **THEN** Admin rejects the update, and a gateway that somehow receives it
  keeps the previous policy for new sessions

### Requirement: Optional bounded metrics

Metrics are optional. When enabled, counters and gauges MUST carry only
bounded labels (direction and close reason) and MUST document what the
limits cover relative to transport and kernel buffers.

#### Scenario: Metrics disabled

- **WHEN** metrics are not enabled
- **THEN** no protection meters are registered and relay behavior is
  unchanged

Source SPEC comments:
- TBD after Design review confirmation
