# divide-upstream-breaker-config

## Purpose

Define the startup configuration and recovery behavior of the Divide upstream circuit breaker.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8581

## Requirements

### Requirement: Startup configuration for the Divide upstream circuit breaker

The gateway MUST expose `shenyu.upstream-circuit-breaker.failure-threshold` and `shenyu.upstream-circuit-breaker.half-open-wait` as independent startup properties. The failure threshold MUST be a positive integer and default to 3; the wait MUST be a duration of at least 1 ms and default to 10 seconds. The configured policy MUST apply consistently to normal forwarding and HTTP failover retry handling. The breaker scope, failure accounting, fail-fast responses, and single-probe recovery semantics MUST otherwise remain unchanged.

#### Scenario: Existing defaults

- **WHEN** the gateway starts without either property and an upstream has consecutive failures
- **THEN** the breaker opens on the third failure and does not admit a half-open probe before 10 seconds have elapsed

#### Scenario: Independent threshold override

- **WHEN** the gateway starts with a failure threshold of 5 and no half-open wait override
- **THEN** the breaker opens on the fifth consecutive failure and retains the 10-second half-open wait

#### Scenario: Independent wait override

- **WHEN** the gateway starts with a half-open wait of 20 seconds and no threshold override
- **THEN** the breaker opens on the third consecutive failure and admits only one half-open probe at a time, no earlier than 20 seconds after opening

#### Scenario: Invalid startup values

- **WHEN** either property cannot be bound, exceeds the supported range, or falls below its minimum
- **THEN** startup fails with an error identifying the offending property rather than silently using a default

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8581#issuecomment-7153115020
