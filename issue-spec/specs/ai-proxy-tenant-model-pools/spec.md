# ai-proxy-tenant-model-pools

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8803

## Requirements

### Requirement: Route virtual models through tenant-authorized weighted pools

An opted-in selector MUST route each request and any subsequent attempt through a model- and capability-compatible, credential-bound target granted to the authenticated tenant, under one admission snapshot and request deadline.

#### Scenario: Caller identity and grants

- **WHEN** two authenticated tenants request the same alias, or an ordinary proxy key is supplied without tenant identity
- **THEN** each tenant can dispatch only to its configured target and credential. Unknown bindings fail before a vendor request.

#### Scenario: Vendor passthrough

- **WHEN** a selector specifies both tenant model routing and vendor passthrough
- **THEN** Admin rejects the update and a gateway receiving this configuration fails before contacting a vendor.

#### Scenario: Model and protocol capability

- **WHEN** a caller requests a tool, streaming, structured JSON or a modality absent from an otherwise eligible target
- **THEN** the target is excluded before selection. Unsupported or unknown features are reported explicitly without dropping the requested input or output.

#### Scenario: Weights and throttling

- **WHEN** concurrent requests reach a weighted pool and one target returns 429
- **THEN** initial traffic follows the configured weights among eligible targets. Throttling temporarily removes the affected tenant target and capacity recovers after cooldown. Exhaustion is observable.

#### Scenario: Attempts and output

- **WHEN** a request is retried, chooses a fallback, streams its first output, or is cancelled
- **THEN** actual attempts reuse tenant and capability admission under the original deadline. No new upstream can append to committed output. Cancellation reaches the owned upstream and releases credentials.

#### Scenario: Publication and observation

- **WHEN** Admin saves an updated policy while a request is active, or an invalid, stale or disabled target is delivered
- **THEN** new admissions see a coherent validated policy, and old snapshots cannot reintroduce revoked targets. Logical alias, actual target and real model stay distinguishable in observations. Credentials never appear in client errors or metric labels.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8803#issuecomment-7303815593
