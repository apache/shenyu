# client-register-provisioner

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8535

## Requirements

### Requirement: Optional Admin client-registration provisioning

Admin MUST discover ordered ClientRegisterProvisioner Spring beans. For each metadata event, Admin MUST invoke supporting beans after a mapped built-in registration returns, or directly if the RPC type has no built-in handler. With no beans, existing registration behavior and legacy publisher and subscriber entry points MUST remain compatible. Callback failures MUST be logged and isolated from subsequent provisioners and metadata items, except fatal VirtualMachineError. Callbacks can run concurrently, so implementations MUST be thread-safe and idempotent. This Admin SPI MUST NOT alter registration or sync payloads.

#### Scenario: Existing registration without extension beans

- **WHEN** Admin starts without provisioner beans and a built-in client registers metadata
- **THEN** Admin carries out its built-in registration as before with no provisioner callbacks

#### Scenario: Matching and unmapped RPC types

- **WHEN** a metadata event has a built-in service or belongs to an unmapped external RPC type
- **THEN** each supporting bean runs after successful built-in registration if mapped, or directly when unmapped, and non-supporting beans are skipped

#### Scenario: Out-of-tree callback fails

- **WHEN** an extension throws a recoverable error during support checking, name resolution or provisioning
- **THEN** Admin logs the failure without aborting the remaining provisioners or metadata items

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8535#issuecomment-7791614974
