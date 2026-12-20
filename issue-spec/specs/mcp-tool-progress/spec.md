# mcp-tool-progress

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9275

## Requirements

### Requirement: Stream bounded numeric progress for one authorized native tool call

Admin and Gateway MUST interpret `progressTools` in the same MCP rule. The default set is empty. A nonempty set requires `responseMode=sse` and must be a subset of `allowedTools`. For example, a rule can select `{"allowedTools":["reports.run"],"progressTools":["reports.run"],"responseMode":"sse"}`. A selected, authorized `tools/call` with `params._meta.progressToken` uses MCP 2026-07-28 at the entry and `native-2026-07-28` on the remote binding. The caller token must be a signed 64-bit integer or a string of at most 128 UTF-16 code units. Calls without a token and unselected tools keep ordinary dispatch.

The gateway MUST retain the request's catalog, grant checks, admission and deadline. The native adapter sends its own unique outbound request ID as the upstream token and requires a successful SSE response. It accepts only correlated `notifications/progress` with finite, strictly increasing `progress` and an optional finite `total`. It flushes each update independently using the original caller token and those numeric fields only. Upstream messages, metadata and identifiers MUST NOT be forwarded in progress. The complete result still passes through the existing result filter. Updates do not create separate attempts, audit records or terminal observations.

Per invocation, the gateway MUST enforce 8 KiB per normalized upstream frame, 64 KiB total raw input and 128 data-bearing events including the terminal. The application queue holds up to eight notifications, with one additional item requested by the merge stage. The entry response byte limit applies to each encoded frame. The original deadline bounds the entire stream. A failed or cancelled call MUST release the owned upstream exchange without replay. Transport cancellation can stop remote computation only when the server observes it.

#### Scenario: Select compatible tools

- **WHEN** an operator selects progress for JSON mode or for a tool outside the allowed set
- **THEN** the shared rule parser rejects the configuration and existing single-result rules remain valid

#### Scenario: Enforce authorization and profile selection

- **WHEN** a caller lacks a tool grant or requests progress for a granted local or legacy tool
- **THEN** an ungranted call retains its ordinary denial and an incompatible authorized call fails with HTTP 400 and JSON-RPC -32602 before dispatching the tool

#### Scenario: Isolate concurrent calls

- **WHEN** two authorized invocations reuse a caller token
- **THEN** each receives only its own numeric updates and a single filtered terminal result on success

#### Scenario: Reject invalid streams

- **WHEN** an event is malformed, miscorrelated, oversized, unsupported, follows a terminal or the stream ends without a terminal
- **THEN** the gateway fails the invocation and closes any committed stream without writing a second response

#### Scenario: Release the exchange

- **WHEN** the consumer overflows the queue, disconnects or fails to write, the upstream fails, or the deadline expires
- **THEN** the gateway records one terminal outcome and terminates any in-flight exchange without resubscribing to the tool

#### Scenario: Verify real incremental delivery

- **WHEN** the pinned TypeScript 2.4.0 client, server and core run the MCP 2026-07-28 fixture through the gateway
- **THEN** the client receives two updates before the controlled upstream returns the result and a separate disconnect is observed by the upstream

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9275#issuecomment-7883165309
