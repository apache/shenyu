# mcp-server-session-retirement

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9646

## Requirements

### Requirement: Bound MCP Server session retirement after configuration changes

Gateways MAY opt in with `shenyu.plugins.mcp.server.session-retirement.enabled=true` (default false). With the policy enabled, MCP Server MUST bound concurrent tracked SSE streams and Streamable HTTP requests per gateway instance (`max-sessions`, default 1024) and enforce a single monotonic finite `grace` from the first ordinary configuration replacement (default 30s, zero forces immediate termination). Existing per-transport session capacity and idle limits (`shenyu.plugins.mcp.server.session.*`) remain orthogonal and continue to apply.

#### Scenario: Ordinary replacement

- **WHEN** MCP Server plugin configuration, selector path or messageEndpoint, selector metadata/handle, or active tool rules change while SSE sessions or Streamable HTTP requests are live
- **THEN** new admissions immediately route to the replacement MCP server and configuration while existing live sessions and detached server generations drain within a single finite grace interval without replaying tool calls. Identical configuration replays (including reordered JSON keys) and changes in unrelated namespaces do not initiate retirement. Repeated reloads cannot extend an active grace deadline.

#### Scenario: Explicit withdrawal

- **WHEN** a selector or plugin namespace is removed, disabled, or absent from a complete plugin snapshot, or an active tool rule present when a session was admitted is removed or disabled
- **THEN** immediately force-close affected active and detached MCP transports and terminate affected tracked sessions, including those already within grace. Duplicate disabled-rule replays do not affect sessions admitted after the rule was removed.

#### Scenario: Terminal signals and resource cleanup

- **WHEN** a client disconnects, grace expires, a server or rule is withdrawn, or the gateway closes
- **THEN** cancel in-flight tool executions without replay, close SDK sessions, remove transport and exchange-holder bindings, and dispose grace timers. Uncommitted retired requests return HTTP 503 JSON-RPC error; committed SSE streams terminate cleanly and dispose their underlying session lifecycle.

#### Scenario: Capacity, configuration, and metrics

- **WHEN** the tracked session limit is reached or startup configuration is invalid
- **THEN** reject excess SSE stream or Streamable HTTP admissions with HTTP 503 before session creation or tool dispatch while allowing already-admitted SSE sessions to deliver messages. Reject blank, negative, unparseable, or unrepresentable grace durations and non-positive max-sessions at startup. Report aggregate retiring MCP session count and nearest remaining grace in seconds without route, session, tool, or payload labels.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9646#issuecomment-8308403037
