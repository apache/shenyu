# remote-mcp-payload-budgets

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9535

## Requirements

### Requirement: Bound remote MCP body bytes per server and exchange

Admin and Gateway MUST accept independent optional JSON integers remoteRequestBytes (1024–65536) and remoteResponseBytes (1024–1048576) on aggregation.servers[], inclusive, defaulting each to 8192 bytes. Each outbound exchange MUST use the immutable binding limits, never entry rules or caller or result metadata. Both profiles MUST limit serialized UTF-8 JSON-RPC requests before dispatch and raw response body bytes during receipt, counting envelopes and SSE framing, not HTTP headers or transfer framing. These bounds MUST NOT replace admission, authorization, deadlines or independent entry checks after transformation.

#### Scenario: Omitted budgets

- **WHEN** a field is absent or an existing four- or five-argument Server or four-argument binding Config is used
- **THEN** omitted limits stay at 8192 bytes and the selected or default legacy profile is preserved

#### Scenario: Bad updates

- **WHEN** a budget is null, non-integral, non-numeric, out of range or duplicated, or a server field is unknown
- **THEN** Admin rejects save/import and the gateway rejects the update without replacing the directory or extending its freshness

#### Scenario: Binding replacement

- **WHEN** limits change while a call is in flight
- **THEN** old calls retain their original limits and new calls on the replacement use its limits; credential matching still requires the same name, endpoint, credential reference and version, not matching budgets

#### Scenario: Supported operations

- **WHEN** legacy initialization, notifications, listing, calls, resource reads or prompt retrieval, or native discovery, tool listing or calls exchange bodies
- **THEN** each message and each page is budgeted separately, without adding native sessions, resources or prompts

#### Scenario: Dispatch and receipt

- **WHEN** a valid message is just below, at or over its limit
- **THEN** sizes through the limit pass the byte check; an oversized request is not sent and an overflowing response, including chunked JSON or SSE, is aborted before complete-body decoding, releasing the owned exchange without replay

#### Scenario: Headers

- **WHEN** any Content-Length is invalid or above the budget, or any Content-Encoding value or comma-separated token is not identity
- **THEN** the response is refused at headers without decompression; absent encoding or identity still requires counting observed body bytes

#### Scenario: Native progress

- **WHEN** a native call streams updates and a terminal result
- **THEN** the entire raw stream counts toward the response budget, including framing; the independent 8 KiB normalized frame, 64 KiB stream and 128 event limits still apply

#### Scenario: Independent entry limits

- **WHEN** an otherwise valid 20 KiB tool or legacy resource result fits the configured remote envelope budget
- **THEN** delivery still requires a sufficient entry budget after transformation; raising only the entry limit cannot lift the remote default

#### Scenario: Cancellation or timeout

- **WHEN** a call is cancelled or expires during receipt
- **THEN** the gateway cancels its owned upstream operation and releases request state without replaying the business call or promising remote rollback

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9535#issuecomment-8170507678
