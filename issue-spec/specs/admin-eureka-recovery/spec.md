# admin-eureka-recovery

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9513

## Requirements

### Requirement: Recover persisted Eureka watchers on Admin startup and ownership changes

A standalone Admin or newly elected cluster master MUST restore Eureka watches and refresh persisted upstreams across namespaces without waiting for Bootstrap. The owner MUST share a single watch per discovery ID and listener node and release its registrations when ownership ends.

#### Scenario: Restart with Bootstrap disconnected

- **WHEN** Admin starts with persisted Eureka selector or proxy selector bindings
- **THEN** it watches their services, refreshes upstreams from the registry and applies later changes to the bound selectors in their own namespaces.

#### Scenario: Repeated synchronization

- **WHEN** startup overlaps a namespace sync or multiple bindings share a service
- **THEN** one watch serves the bindings and each binding receives one update per subsequent registry event.

#### Scenario: Ownership changes

- **WHEN** the master steps down or Admin stops
- **THEN** it releases its Eureka clients, ignores late callbacks and leaves recovery to the next owner. A follower cannot create another poller through a namespace sync.

#### Scenario: Failed discovery

- **WHEN** one Eureka configuration is invalid or its watch cannot start
- **THEN** report the affected discovery, keep its stored upstreams and continue recovering other discoveries. Use the existing retry path for transient watch failures.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9513#issuecomment-8151964811
