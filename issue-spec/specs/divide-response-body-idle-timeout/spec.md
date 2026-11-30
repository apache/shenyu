# divide-response-body-idle-timeout

## Purpose

**Rule configuration**

A Divide rule may specify an integer `streamIdleTimeout` of 1 through 300000
milliseconds. Admin rejects invalid values before accepting the rule. A missing
or null value retains the existing global timeouts. The gateway captures the
matched value for the lifetime of the request.

**Response receipt**

Both built-in HTTP clients apply the rule to every content type. Existing
header timeouts apply until final response headers arrive. During the body,
the idle interval replaces global read and response timeouts and restarts on
nonempty data. HTTPRoute attempt and request deadlines retain their budgets.

Expiry cancels upstream work, logs the timeout and returns HTTP 504 if the
response is uncommitted. A committed response ends with an error. Neither
case retries the request. Completion, error and cancellation release the
request's policy before HTTP/1.1 pool reuse. On HTTP/2, each stream owns its
body timeout. A physical connection read timeout preserves opted-in bodies
while terminating unprotected streams sharing that connection.

[Issue #8455](https://github.com/apache/shenyu/issues/8455)

Proposal Issues:
- https://github.com/apache/shenyu/issues/8784

## Requirements

### Requirement: Apply per-rule body idle timeouts without changing other HTTP requests

The gateway MUST support a Divide rule with a body-idle interval from 1 through 300000 ms. Capture it per request, retain the original header and overall deadlines, and time out after inactivity during the body without replaying a committed response.

#### Scenario: Accepted and absent values

- **WHEN** A rule is saved or synchronized with a valid integer, decimal digit string, or an absent value
- **THEN** Admin and the gateway agree on the value; omission uses existing timing, and invalid values are rejected.

#### Scenario: Per-attempt lifecycle

- **WHEN** Final headers have arrived and body data arrives intermittently
- **THEN** Reset the body-idle interval on nonempty chunks. Preserve header timeout, overall deadline and existing error semantics.

#### Scenario: HTTP stream isolation

- **WHEN** An opted-in body stalls, finishes or is cancelled on a pooled connection
- **THEN** Cancel only the relevant upstream work, preserve siblings, and restore default timing before the next request.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8784#issuecomment-7281557471
