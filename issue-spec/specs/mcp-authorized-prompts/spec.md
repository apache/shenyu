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

# Authorized MCP prompts

Source: [SPEC-9062001](https://github.com/apache/shenyu/issues/9062#issuecomment-7647479453)

## Requirement: Authorize prompt discovery and retrieval against the same catalog

Agent Gateway MUST intersect the matched rule and trusted prompt permissions for both list and get, with explicit denial taking precedence. A tool grant MUST NOT grant prompt access. Remote names MUST use the server name followed by a dot and the upstream prompt name. The gateway MUST validate string arguments before dispatch, bound discovery and results, and return only supported text messages. Resolving a prompt MUST NOT execute a tool. In-flight calls retain their captured generation, identity and deadline.

### Scenario: Opt-in and naming

- **WHEN** a matched rule enables prompts and authorized definitions are available
- **THEN** the gateway advertises prompts, keeps explicit local names, qualifies every remote name, and rejects collisions without fallback

### Scenario: Denied or revoked grant

- **WHEN** a caller lacks a prompt grant or has a matching deny
- **THEN** the prompt is absent from the authorized list and get cannot invoke its provider or upstream

### Scenario: Invalid input or result

- **WHEN** a caller supplies an unknown argument, omits a required argument, or an upstream returns unsupported media
- **THEN** invalid arguments fail before execution and an unsupported result is rejected explicitly

### Scenario: Bounded publication

- **WHEN** a server returns multiple pages, repeats a cursor, or its configuration is withdrawn
- **THEN** only a complete valid generation is published, invalid or withdrawn remote definitions cannot be leased by new calls, and inbound cursors are rejected

### Scenario: Cancellation and recovery

- **WHEN** a prompt request is cancelled or its catalog is refreshed
- **THEN** request-owned work is released, the original get is never replayed, and an old cleanup error alone cannot disable later refreshes
