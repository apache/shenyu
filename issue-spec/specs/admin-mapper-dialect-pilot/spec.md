# admin-mapper-dialect-pilot

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8774

## Requirements

### Requirement: Preserve Admin mapper behavior across dialects while evaluating a limited CRUD pilot

Selector list and count MUST apply the same namespace, permission and filter predicates. An opt-in Admin mapper pilot MUST preserve existing service behavior and publish actual comparison results for each supported database family before broader adoption.

#### Scenario: Preserve scope and page results

- **WHEN** a selector query uses namespace, plugin, name or permitted ID filters, including an empty permission list
- **THEN** the native list and count apply identical restrictions, retain ordering and PageHelper behavior, and do not expose other namespaces.

#### Scenario: Compare both factories on real databases

- **WHEN** the baseline and new factories load all Admin mapper XML on the pinned H2, MySQL, PostgreSQL, Oracle, openGauss and OceanBase configurations
- **THEN** record actual driver, server, selected mapped statements, mode and pagination. Run representative CRUD, type/null, affected row and rollback checks and label pre-existing differences.

#### Scenario: Keep the experiment reversible

- **WHEN** a maintainer enables the test-only framework pilot for one tag mapper
- **THEN** the pilot exercises generated and retained SQL with application-owned IDs and known field semantics. The normal build retains its original factory, PageHelper and dependencies. Publish the measured tradeoffs and scope limits.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8774#issuecomment-7279843053
