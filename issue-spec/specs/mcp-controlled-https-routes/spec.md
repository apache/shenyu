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

# Controlled MCP HTTPS routes

Source: [SPEC-9056001](https://github.com/apache/shenyu/issues/9056#issuecomment-7647447214)

## Requirement: Bind outbound MCP HTTPS connections to approved destinations

For a hostname target, the gateway MUST connect only to the IPv4 address approved for the exact HTTPS endpoint and MUST validate the original hostname and certificate chain. It MUST reject missing or inconsistent mappings, prohibit redirects and proxy fallback, and keep credentials scoped to the selected service and version. Fixed-IP configurations MUST remain compatible. A retired binding MUST stop accepting new calls while existing leases retain their original transport until release.

### Scenario: Approved hostname

- **WHEN** a trusted route pins a hostname endpoint and the upstream presents a valid certificate for that name
- **THEN** the connection uses the pinned address and the configured hostname for TLS, even if system DNS would yield another address

### Scenario: Invalid destination

- **WHEN** a hostname has no pin, an endpoint differs from the approved route, or TLS validation fails
- **THEN** the request fails closed without falling back to another address or forwarding service credentials to a different target

### Scenario: Rotation or withdrawal

- **WHEN** an operator replaces or withdraws a binding during an admitted request
- **THEN** new calls cannot use the retired binding, the in-flight call keeps its captured version, and the old client is released after its leases drain

### Scenario: Transport lifecycle

- **WHEN** a request is cancelled or an upstream session expires
- **THEN** request-owned work is cancelled or the expired binding is invalidated, and recovery does not repeat a dispatched tool call
