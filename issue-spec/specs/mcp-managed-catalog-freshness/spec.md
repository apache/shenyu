# mcp-managed-catalog-freshness

## Purpose

Bound remote MCP catalog freshness and recover from discovery failures while preserving configuration, lease and admission boundaries.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9114

## Requirements

### Requirement: Bound managed remote MCP catalog freshness and recovery

The gateway MUST accept bounded discovery concurrency and timing through the shared configuration validator, with serial discovery by default. A fresh complete generation MUST be published atomically with its monotonic publication time. The gateway MUST refuse new leases when the snapshot reaches its freshness deadline, allow existing leases to drain, and fence late results from superseded configuration. The control queue MUST permit at most one next scheduled attempt. Every attempt MUST re-resolve trusted credentials. Metrics MUST use bounded, secret-free series and their sources MUST be removed on shutdown.

#### Scenario: Validate trusted refresh configuration

- **WHEN** trusted configuration omits refresh settings or supplies explicit settings
- **THEN** omitted values select serial discovery, a 60-second interval, a one-second initial backoff, a 30-second ceiling and three fast retries. Accept concurrency from one through eight, an interval from five seconds through one hour, ordered backoff from one second through the interval, and zero through eight fast retries. Reject invalid values before persistence or discovery.

#### Scenario: Enforce expiry even if the timer is delayed

- **WHEN** the last successful snapshot reaches the configured interval, including when the scheduler has not run
- **THEN** new remote operations cannot lease it and existing leases may finish. A successful discovery publishes tools and enabled resources together and establishes a new freshness deadline.

#### Scenario: Recover from a temporary outage

- **WHEN** discovery fails temporarily and the configuration is still current
- **THEN** the default fast retries wait one, two and four seconds, followed by 60-second probes. Configured exponential waits are capped by the policy. Security and invalid-definition failures use the normal interval. A successful probe restores availability without replaying tool calls.

#### Scenario: Fence configuration changes and close

- **WHEN** configuration is replaced, rejected, disabled or closed
- **THEN** a valid replacement withdraws access before resolving new credentials, a rejected configuration does not renew the previous freshness deadline, and disable or close immediately withdraws access. Superseded work cannot publish, and controller queues shared with the application survive catalog polling.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9114#issuecomment-7730162849
