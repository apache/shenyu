# registration-http-v1-interop

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8770

## Requirements

### Requirement: Register a service through the HTTP v1 protocol without Java types

The HTTP v1 registration contract MUST describe accepted wire inputs, acknowledgement and failure semantics. A separately credentialed business service MUST be able to use the scoped reference sender and listener to register an authorized HTTP route and upstream, renew the service address and remove it without access to Admin credentials or policy-management APIs.

#### Scenario: Negotiate and interpret v1

- **WHEN** an implementation sends headerless v1, explicit v1, an unsupported version, invalid input, or receives an error envelope
- **THEN** the wire contract describes the actual gateway-instance and business registration endpoints, version and capability headers, field types, response bodies and existing optional fenced operations. The sender treats only an expected registration acknowledgement as acceptance.

#### Scenario: Publish scoped HTTP registrations

- **WHEN** a service presents a current credential for its configured namespace, service, backend endpoint and routes
- **THEN** the reference listener accepts only matching metadata, URI register, heartbeat and offline operations. The private publisher authenticates to Admin independently. An unknown, expired or mismatched identity cannot publish configuration or use an operator endpoint through the listener.

#### Scenario: Existing and independent clients interoperate

- **WHEN** a pinned Java HTTP producer and a non-Java reference producer register their respective endpoints, serve a request through ShenYu, heartbeat and go offline
- **THEN** each client can distinguish enqueue acknowledgement, observable persisted configuration and actual routing. Removing the endpoint eventually stops routing to that service. Repeated lifecycle events do not create duplicate logical endpoints.

#### Scenario: Handle transient authentication and delivery failures

- **WHEN** a trusted publisher receives an authentication rejection, an ambiguous transport failure or an invalid server reply
- **THEN** it may renew its private session once after an explicit pre-dispatch authentication rejection. It reports unsuccessful or uncertain publication without automatically replaying an ambiguous request or exposing credentials. A service credential can be renewed or withdrawn independently.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8770#issuecomment-7279355706
