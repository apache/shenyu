# registration-upstream-readiness-probes

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8744

## Requirements

### Requirement: Gate business-upstream selection on required gateway-local readiness

A Divide operator MAY require an independently authorized TCP-connect or HTTP GET/HEAD readiness capability for a selector in its namespace. The service advertises a capability through open JSON registration at its registered service origin. The operator controls permitted literal addresses, ports, protocol, expected response, timing, thresholds, concurrency and backoff. The gateway MUST NOT follow redirects, resolve a client-supplied hostname, send credentials or accept an alternate destination. Unsupported credential references and malformed descriptors MUST NOT result in probe traffic or admission.

#### Scenario: Legacy and cold admission

- **WHEN** the selector has no readiness policy
- **THEN** existing admission and upstream checking continue unchanged.
- **WHEN** a required policy exists and its member lacks a matching capability or fresh positive local evidence
- **THEN** this gateway excludes the member from new selections, including retries.

#### Scenario: Independent gateway observations

- **WHEN** the same registered instance is live and globally ready but only one of two gateways can reach its advertised readiness endpoint
- **THEN** the gateways reach independent local routing decisions after the configured thresholds; neither probe writes global membership, declared readiness, or breaker state.
- **WHEN** business readiness repeatedly fails while heartbeats continue, then recovers
- **THEN** the failure threshold excludes it and the recovery threshold restores local admission only while the evidence is fresh and global admission permits it.

#### Scenario: Membership, invalidation and resource limits

- **WHEN** the discovery provider removes a member, marks it offline or the instance declares unready or draining
- **THEN** a late local success cannot restore it; a re-added or changed member needs fresh evidence.
- **WHEN** a check consumes its deadline or all configured workers are busy
- **THEN** probe traffic remains bounded, excess work waits without unbounded queued requests, and expired evidence cannot admit a member.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8744#issuecomment-7271893124
