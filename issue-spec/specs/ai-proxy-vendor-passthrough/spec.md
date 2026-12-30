# ai-proxy-vendor-passthrough

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8783

## Requirements

### Requirement: Forward native AI traffic using the caller credential and preserve vendor errors

An explicitly selected native request uses its original wire content and caller credential at the configured endpoint. The gateway MUST preserve the original vendor result unless a bounded, eligible same-endpoint 429 replay can actually start.

When the mode is absent or `converted`, the existing provider, credential and conversion rules apply.

When the mode is `passthrough`, the matched selector must specify a valid HTTP(S) base URL. An unknown mode or invalid target must fail before forwarding. A request must use the mode and target from the same selector update.

The upstream receives the caller's vendor credentials, including credentials in the query. A configured provider key and the proxy-key lookup do not apply.

The upstream authority comes from the selector. The gateway copies the method, raw path and raw query. An optional literal prefix is removed once at a segment boundary. An exact prefix match resolves to the base directory. A mismatch returns 400.

Forward end-to-end headers and their repeated values. Remove connection-specific headers, including fields nominated by `Connection`, and derive the outbound `Host` from the upstream address. Forward caller-supplied trace headers under the same rules. Tunnels and protocol upgrades are unsupported.

Read the inbound request once, forwarding chunks with backpressure. Bound the upload to 5 MiB or the configured smaller transport budget. An unknown-length upload can reach the vendor before the gateway detects overflow.

Forward the vendor's HTTP status, end-to-end response headers and body bytes, including errors, redirects and SSE. A client disconnect must cancel the upstream operation. Preserve HTTP-client deadlines and response budgets.

Only a vendor HTTP 429 may trigger a same-endpoint retry. Retain a bounded byte copy during the first upload. Require its completion, permission under the status replay policy, an available streaming retry and time to honor Retry-After within the shared deadline. Preserve a retry-eligible 429 until the next attempt starts. If the retry delay no longer fits after reading the body, forward the vendor status, headers and bytes. If the body exceeds 16 KiB, stream the buffered prefix and remaining bytes immediately and skip the retry. Transport failures, 5xx, cancellation and downstream writes never trigger replay.

Passthrough bypasses model overrides, conversion, fallback, structured-output repair and the AI response cache.

Reject potentially overlapping enabled AI content-policy and passthrough selectors in the same namespace on configuration writes. With stable paths, allow selectors whose fixed URI segments diverge, such as `/claude/a/**` and `/claude/b/**`. If an incompatible policy runs during configuration synchronization, reject the request before contacting the vendor. Ordinary routes can still append prompt messages.

Keep logical request and attempt observation. Read usage from understood Chat Completions and Responses JSON or SSE without changing the body. Report unsupported native formats without synthesizing token counts. The token limiter retains ownership of admission and quota accounting.

#### Scenario: Native wire and status

- **WHEN** A native request is routed with an explicit endpoint and optional stripPrefix
- **THEN** Forward the method, raw remaining path and query, end-to-end headers and body, and stream the vendor status and body including SSE.

#### Scenario: Retry budget

- **WHEN** The upstream returns 429 and its error body or retry delay exhausts the deadline
- **THEN** Return the original vendor 429 with its headers and body, with no second dispatch.

#### Scenario: Converted configuration and conflicts

- **WHEN** A converted selector is updated or a native selector overlaps body-changing behavior
- **THEN** Preserve the converted credential contract, reject invalid native configuration and fail closed for an active conflict before dispatch.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8783#issuecomment-7281567032
