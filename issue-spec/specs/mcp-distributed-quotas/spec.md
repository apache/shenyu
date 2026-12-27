<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements. See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License. You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Distributed MCP quotas

Source: [SPEC-9059001](https://github.com/apache/shenyu/issues/9059#issuecomment-7647469908)

## Requirement: Apply distributed quotas to authorized MCP tool invocations

When enabled, the gateway MUST use trusted tenant and subject identities and admit local and remote tools/call through the same distributed policy after security and resource checks. An admitted call MUST debit both fixed invocation windows and acquire a unique concurrency lease atomically. A rejection MUST acquire no lease and consume no invocation. Shadow evaluation MUST use separate state and allow otherwise permitted traffic. Metrics and audit MUST distinguish policy decisions from logical outcomes without recording tool arguments or results.

### Scenario: Concurrent replicas

- **WHEN** two gateways contend for the last enforce slot for one subject
- **THEN** only the admitted invocation executes and the other is rejected without consuming another invocation or lease

### Scenario: Termination and crash recovery

- **WHEN** a call completes, fails or is cancelled, or its gateway disappears
- **THEN** only its lease can be released, repeated release is harmless, a missing release expires at the Redis deadline and invocation counts are never refunded

### Scenario: Policy outage

- **WHEN** Redis admission fails with fail-open disabled
- **THEN** enforce returns a policy error and shadow records a would-deny and continues. Explicit fail-open allows execution with a policy error and no synthetic lease

### Scenario: Lease duration

- **WHEN** the tool deadline exceeds the lease TTL
- **THEN** Redis admission is skipped, enforce rejects even with fail-open enabled, and shadow records the policy error and continues under the original deadline

### Scenario: Mandatory checks

- **WHEN** identity is missing or authorization or resource admission fails
- **THEN** the call remains blocked in both modes and never consumes a distributed invocation
