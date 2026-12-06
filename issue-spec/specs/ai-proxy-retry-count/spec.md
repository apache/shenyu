# ai-proxy-retry-count

## Purpose

Define the behavior contract for the started retry count that the shared AI
observability contracts expose.

This capability is the first of the operational fields requested by
https://github.com/apache/shenyu/issues/8125 , which is the task issue tracking
that work. It is specified on its own so that the counting semantics can be
agreed before the remaining operational fields — the fallback target
references, the fallback reason, the budget fields and the final status — are
specified.

The draft retains audit schema version 2 while adding an optional field. The
version is shared by AI and MCP terminal records, so a version bump would also
affect MCP records. Audit records are backward compatible, and a consumer that
does not know the field does not read it, so the version is deliberately left
unchanged.

Related AI Proxy orchestration and extension contract planning artifacts:

- Proposal: https://github.com/apache/shenyu/issues/8465
- Design: https://github.com/apache/shenyu/issues/8466
- Implement: https://github.com/apache/shenyu/issues/8467
- SPEC: `SPEC-8465001`
- TASK: `TASK-8466001`

The retry count projects the retry facts that those artifacts already place
inside the AI Proxy attempt lifecycle onto the shared audit contract. It adds
no new attempt decision and no new retry policy.

## Requirements

### Requirement: The shared attempt lifecycle counts the retries that actually started

The shared AI attempt lifecycle MUST report, on the logical request, the number
of retries that actually started.

The count MUST be incremented when an attempt is accepted with the retry kind.
A retry that was decided but never became an attempt MUST NOT contribute,
including a retry blocked from replay and a retry cancelled during its
backoff. The primary attempt and the fallback attempt MUST NOT be counted as
retries.

The count MUST travel on the logical request facts. An attempt record describes
one attempt and MUST NOT carry a retry count. A governance observation is not
an execution result and MUST NOT carry a retry count either.

The count MUST distinguish "no retry started" from "not observed". A logical
request with no retry MUST report zero. A logical request whose retry count was
not observed MUST leave the field absent, and MUST NOT report zero in its place.

#### Scenario: Primary, retries and one fallback

- **WHEN** a logical request performs a primary attempt, two retries and one fallback attempt
- **THEN** the retry count is two
- **AND** the primary attempt and the fallback attempt are not counted as retries
- **AND** the attempt records show four attempts in total
- **AND** the attempt records carry no retry count

#### Scenario: A retry that was decided but never started

- **WHEN** a logical request is cancelled while a scheduled retry is waiting in its backoff
- **THEN** the retry count is zero
- **AND** the logical outcome is a cancellation
- **AND** only the primary attempt is reported

#### Scenario: A suppressed retry never becomes an attempt

- **WHEN** a scheduled retry is not started because the request was refused before the attempt
- **THEN** the retry is not counted
- **AND** no attempt record is produced for it

#### Scenario: An unobserved count stays absent

- **WHEN** a logical request carries no observed retry count
- **THEN** the audit record leaves the field absent
- **AND** the audit sink omits the field from its output rather than printing zero

#### Scenario: A request that never reached an attempt

- **WHEN** a request is refused before any upstream attempt starts
- **THEN** the retry count was never observed and the field stays absent
- **AND** it is NOT reported as zero

#### Scenario: An executed request that did not retry

- **WHEN** a request started at least one attempt and never retried
- **THEN** the retry count is zero
- **AND** zero is a reported fact, distinct from an absent count

### Requirement: The audit record rejects a retry count it cannot own

The audit event builder MUST reject a retry count on a record that is not a
logical record, and MUST reject a negative retry count.

#### Scenario: An attempt or governance record with a retry count

- **WHEN** a retry count is supplied for an attempt record or a governance observation
- **THEN** the record is rejected

#### Scenario: A negative retry count

- **WHEN** a negative retry count is supplied for a logical record
- **THEN** the record is rejected

### Requirement: A request refused during precheck does not start an attempt

On the forwarding path, the WebClient transport MUST precheck the HTTP method,
destination, and known request size before registering the attempt. A refusal
at this point MUST NOT create an attempt record or increment the retry count.
The logical retry count stays absent if no previous attempt started.

The default precheck does nothing so that other transports can opt in to
checking their own prerequisites. Failures detected after registration,
including connector validation, connection failures, DNS failures and
timeouts, remain attempt outcomes.

A request that is legitimate MUST NOT be refused. A request without headers is
legitimate, so an absent header map is read as an empty one and the request is
sent.

The gateway status of such a refusal MUST stay the one the gateway reported
before the refusal became knowable, because the status is the gateway's
outward behavior. A request the gateway could not build at all, such as one
that declares no HTTP method, keeps the internal error status the gateway
reported for such a request. A destination the gateway could not reach, such
as one without a host, with a scheme the transport does not speak or with a
port outside the port range, keeps the bad gateway status the gateway
reported for such a destination. A method that is present but cannot form a
request line also keeps the previously reported bad gateway status.

If the buffered body or declared streaming upload size is already known to
exceed its limit, the gateway MUST report payload too large (`413`) even if
the request also has an invalid method or destination.

The precheck covers the forwarding path. The streaming path prepares the
upload first and registers its attempt afterwards, so the streaming path
checks the declared size, the method and the destination while preparing the
request, before the attempt is registered. A failure that only the upload can
discover, such as a body that exceeds the upload budget, stays on the publisher the streaming
prepare returns and keeps its attempt. The two paths therefore have different
guarantees and MUST NOT be described as one.

A refusal made before the attempt is registered MUST bypass the retry
classification. It never started an attempt, so the retry policy MUST NOT see
it and the request MUST NOT be asked again. The status of the refusal is
unaffected: the gateway still reports the status the refusal carries.

#### Scenario: A request without an HTTP method

- **WHEN** a provider builds an upstream request without an HTTP method
- **THEN** the transport refuses it before the attempt is registered
- **AND** no attempt record is produced
- **AND** the logical retry count stays absent rather than being reported as zero

#### Scenario: A request for a destination the transport does not speak

- **WHEN** a provider builds an upstream request for a destination without a host
  or with a scheme the transport does not speak
- **THEN** the transport refuses it before the attempt is registered
- **AND** the upstream is not contacted

#### Scenario: A request for a destination with a port outside the port range

- **WHEN** a provider builds an upstream request for a destination whose port is
  zero or above the highest port
- **THEN** the transport refuses it before the attempt is registered
- **AND** the upstream is not contacted
- **AND** no attempt record is produced

#### Scenario: A request whose method cannot form a request line

- **WHEN** a provider builds an upstream request whose method carries a space or
  a control character
- **THEN** the transport refuses it before the attempt is registered
- **AND** the gateway keeps the previously reported bad gateway status
- **AND** a method that is absent altogether keeps the internal error status,
  because the gateway could not build a request at all

#### Scenario: A method the upstream does not know

- **WHEN** a provider builds an upstream request whose method is a valid HTTP token
  that the upstream does not know
- **THEN** the transport sends it
- **AND** the upstream answer is reported as an attempt outcome

#### Scenario: A request without headers

- **WHEN** a provider builds an upstream request without any header
- **THEN** the transport sends it with no header
- **AND** the request is reported as an attempt that reached the upstream

#### Scenario: The upstream cannot be reached

- **WHEN** the transport fails to connect to the upstream, or fails to resolve the
  upstream name
- **THEN** the failure is reported as a transport failure
- **AND** the attempt remains an attempt

#### Scenario: The gateway status of a local refusal

- **WHEN** the transport refuses a request before registering the attempt
- **THEN** the gateway reports the same status it reported for that request before
  the refusal became knowable
- **AND** a request the gateway could not build keeps the internal error status
- **AND** a destination the gateway could not reach keeps the bad gateway status

#### Scenario: A request that is too large and unsendable keeps the size status

- **WHEN** the buffered body or declared streaming upload size exceeds its limit
  and the request also has an invalid method or destination
- **THEN** the gateway reports payload too large (`413`)
- **AND** no attempt record is produced

#### Scenario: A local refusal is not retried

- **WHEN** the transport refuses a request before registering the attempt
- **THEN** the request is not sent again
- **AND** the refusal does not increment the retry count
- **AND** the transport is asked to check the request exactly once, because the
  refusal bypasses the retry classification
- **AND** the gateway still reports the status the refusal carries

#### Scenario: The streaming path refuses bad metadata when the request is prepared

- **WHEN** the streaming path prepares an upload whose method or destination the
  transport cannot send
- **THEN** the transport refuses it while the request is prepared, before the
  attempt is registered
- **AND** no attempt record is produced
- **AND** the upload is never subscribed

#### Scenario: A streaming failure found during the upload keeps its attempt

- **WHEN** the streaming upload fails after the attempt was registered
- **THEN** the failure is reported on the publisher the prepare returned
- **AND** the attempt remains an attempt

## Out of scope

The remaining operational fields of https://github.com/apache/shenyu/issues/8125
are not specified here: the fallback target references, the fallback reason, the
request budget fields, the final status, and the attempt timing boundaries.
They depend on decisions that are still open, including the provider-qualified
target reference.

The audit schema version strategy is not among them. This specification settles
the version for this capability: the version stays unchanged, as described above.
