# websocket-session-retirement

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9606

## Requirements

### Requirement: Bound WebSocket sessions across configuration changes

The gateway MUST offer opt-in WebSocket session retirement through `shenyu.plugins.websocket.session-retirement`. The defaults are `enabled=false`, `grace=30s` and `max-sessions=1024` per gateway. With retirement enabled the gateway MUST keep an admitted relay on its original upstream, without replay, and bound its lifetime after replacement.

#### Scenario: Replace a route

- **WHEN** a discovery update removes the selected upstream from service or the matched selector, rule or plugin configuration changes
- **THEN** new connections use current routing. Affected sessions receive one grace period from the first change. Identical updates and unrelated routes leave live sessions alone. Further changes cannot extend grace.

#### Scenario: Withdraw a route or expire grace

- **WHEN** the rule, selector or plugin is removed or disabled, or grace expires (including zero grace)
- **THEN** the gateway cancels pending work and initiates closure of both upgraded peers with status 1001 where deliverable. Explicit withdrawals take effect immediately, including during grace.

#### Scenario: Bound tracking and release resources

- **WHEN** pending handshakes and live relays reach max-sessions
- **THEN** the gateway rejects excess upgrades with HTTP 503 before upstream dispatch. Termination, disconnect, failure or cancellation releases the slot and any timer. Aggregate metrics expose retiring count and nearest remaining grace.

#### Scenario: Validate opt-in limits

- **WHEN** the enabled policy has a negative or unrepresentable grace or a nonpositive capacity
- **THEN** startup fails. With the policy disabled the existing relay runs without retirement limits.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9606#issuecomment-8243353862
