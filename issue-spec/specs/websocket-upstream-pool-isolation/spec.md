# websocket-upstream-pool-isolation

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8725

## Requirements

### Requirement: Default WebSocket upstream connection isolation

A gateway using the built-in HTTP and WebSocket transports MUST isolate WebSocket upstream connection capacity from default HTTP capacity without any new rule or pool-group configuration, even for the same origin. It MUST retain existing per-pool settings and transport behavior, retain the no-HTTP-timeout-handlers behavior for proxied WebSocket channels, and leave opt-in Divide pool-group behavior unchanged. Managed WebSocket resources MUST be disposed by their owner and distinguishable in connection-pool metrics. Explicit custom ownership and standalone WebSocket fallback MUST remain compatible.

#### Scenario: Same origin, saturated WebSocket pool

- **WHEN** the built-in HTTP and WebSocket starters are enabled, no named pool group is selected, and live WebSocket sessions fill their upstream pool
- **THEN** another WebSocket cannot obtain a slot, but an ordinary HTTP request to the exact same upstream origin is still forwarded through independent capacity

#### Scenario: Existing settings and named groups

- **WHEN** a gateway has outbound transport settings or a Divide rule selects a named group
- **THEN** the managed WebSocket client inherits the outbound settings without HTTP channel idle/read/write handlers, and named Divide groups retain their own resource and selection behavior

#### Scenario: Shutdown and embedding

- **WHEN** the context owning the managed WebSocket transport shuts down
- **THEN** its provider releases its resources, without taking ownership of an application-supplied client or changing the behavior of the standalone/custom transport fallback

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8725#issuecomment-7268360097
