# gateway-tls-certificate-lifecycle

## Purpose

Define the long-lived behavior contract for managed gateway TLS certificate sources, validated
replacement, restart-free rotation and expiry visibility.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8762

## Requirements

### Requirement: Validated certificate replacement

Before a replacement certificate can serve new TLS handshakes, the gateway MUST parse the certificate chain, verify that the leaf private key belongs to the leaf certificate, and check that the leaf is within its validity window at activation time. If any check fails, the previously active certificate MUST continue serving new handshakes, the failure MUST be recorded as one bounded event without key material or certificate bytes, and the gateway MUST keep running. Initial startup MUST still fail when the configured mode has no usable certificate.

#### Scenario: Mismatched private key

- **WHEN** a certificate source supplies a leaf certificate and a private key that do not belong together
- **THEN** the replacement is rejected, the previous certificate still serves new handshakes, and the failure is reported without the key or certificate content

#### Scenario: Malformed or expired replacement

- **WHEN** a replacement chain cannot be parsed, or its leaf has expired
- **THEN** the replacement is rejected and the previous certificate keeps serving

#### Scenario: Successful replacement

- **WHEN** a source supplies a parseable chain whose private key matches the leaf and which is within its validity window
- **THEN** new handshakes use the replacement and the previous provider is no longer reachable from new handshakes

#### Scenario: No usable certificate at startup

- **WHEN** the gateway starts with SNI enabled and the configured source yields no usable certificate
- **THEN** startup fails as it does today, rather than starting without a server certificate

### Requirement: Restart-free rotation from managed sources

The gateway MUST apply a validated replacement from a managed certificate source to new TLS handshakes without restarting: a changed file when a nonzero reload interval is configured, and changed Kubernetes Secret data referenced by an Ingress or by the default Secret. Established connections MUST keep their negotiated session and MUST NOT be closed by rotation. Removing a source MUST NOT remove a certificate mapping that another owner still references, and an unavailable source MUST leave the previous certificate serving.

#### Scenario: File content changes

- **WHEN** a configured PEM file pair is replaced and a nonzero reload interval is configured
- **THEN** the next handshakes after the reload use the new certificate, and no restart is required

#### Scenario: Kubernetes Secret changes without an Ingress change

- **WHEN** the data of a Secret referenced by an Ingress or by the default Secret changes, and the Ingress object itself is unchanged
- **THEN** the SNI mapping for the affected hosts uses the new certificate

#### Scenario: Established connection during rotation

- **WHEN** a connection is established and its certificate is then replaced
- **THEN** the established connection continues with its negotiated session and is not terminated by the rotation

#### Scenario: Shared certificate removal

- **WHEN** one Ingress stops referencing a Secret that another Ingress still references
- **THEN** the mapping for the shared host remains until the last reference is removed

#### Scenario: Ownership handover after Ingress removal

- **WHEN** the Ingress that owns a host's provider is deleted or stops declaring the host while another Ingress still declares it
- **THEN** the surviving Ingress claims the host and its certificate serves new handshakes

#### Scenario: Default certificate covers a released host

- **WHEN** the last Ingress declaring a host stops declaring it and the default Secret covers that host
- **THEN** the host keeps being served by the default certificate instead of falling back to the startup context

#### Scenario: Manual certificate mode ignores the default Secret

- **WHEN** `shenyu.netty.http.sni.mod` is `manual` and the default Secret changes
- **THEN** providers loaded from `shenyu.netty.http.sni.certificates` are unchanged

#### Scenario: Source unavailable

- **WHEN** a file or Secret cannot be read during a rotation attempt
- **THEN** the previous certificate keeps serving and the failure is reported

### Requirement: Certificate identity and expiry visibility

The gateway MUST expose, for each active certificate, its host pattern, subject, issuer, notBefore and notAfter, source identifier, source revision and the outcome of the last rotation attempt, through the existing diagnostics mechanism and an optional expiry metric. Neither surface may contain private keys, certificate bytes, key file contents or request data.

#### Scenario: Inspecting active certificates

- **WHEN** an operator reads the diagnostics certificate section
- **THEN** each active certificate is listed with its host pattern, subject, issuer, validity window, source identity and last rotation outcome

#### Scenario: Approaching expiry

- **WHEN** an active certificate's notAfter is in the future
- **THEN** the expiry metric reports the remaining seconds for that certificate, and a failed rotation is observable as a separate counter or status

#### Scenario: Failure reporting

- **WHEN** a rotation is rejected because of a validation or source failure
- **THEN** the last rotation outcome and a bounded reason are visible, without key material or certificate payloads

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8762#issuecomment-7275455523
- https://github.com/apache/shenyu/issues/8762#issuecomment-7275457296
- https://github.com/apache/shenyu/issues/8762#issuecomment-7275459179
