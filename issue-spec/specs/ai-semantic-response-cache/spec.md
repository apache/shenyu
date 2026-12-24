# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements.  See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License.  You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# ai-semantic-response-cache

## Purpose

Define the long-lived behavior contract for opt-in semantic reuse of exact AI
Proxy response-cache entries.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8050

## Requirements

### Requirement: authorize semantic reuse inside the exact-cache contract

Semantic matching MUST only run for a request that the exact response cache has
already accepted as eligible and that carries a verified `AiResponseCacheScope`.
A semantic hit MUST resolve to an exact cache key and replay that stored entry
under the existing isolation, header-filtering, byte-limit and TTL rules. It MUST
NOT create a second storage format or authorize reuse from client headers,
diagnostic context or provider responses alone. Semantic matching MUST be
disabled by default, independently switchable, and every index partition MUST
bind the verified scope, route, provider, model, embedding model/version and
knowledge-base revision. `failure-mode` MUST decide whether a lookup failure
bypasses to the upstream or fails the request, and semantic hits, lookup
failures and writes MUST be counted separately from exact cache counters.

#### Scenario: semantic hit after an exact miss

- **WHEN** an authorized eligible request misses its exact key and the last user
  message is semantically similar to an indexed entry in the same partition
- **THEN** the gateway replays the stored exact entry without opening an upstream
  request

#### Scenario: tool and streaming requests remain excluded

- **WHEN** a request streams, uses fallback, contains tool-bearing or unsupported
  fields, or lacks a verified scope
- **THEN** no embedding call or semantic lookup occurs for it

#### Scenario: disabled semantic matching

- **WHEN** `semantic-cache.enabled` is absent or false
- **THEN** the starter creates no semantic index or lookup adapter and exact
  caching behavior is unchanged

#### Scenario: tenant or knowledge revision boundary

- **WHEN** two requests share question text but have different verified tenants
  or knowledge-base revisions
- **THEN** a vector indexed for one partition MUST NOT produce a hit for the other

#### Scenario: bounded index

- **WHEN** a partition reaches its configured entry limit, the aggregate weight
  budget is reached, or an entry exceeds its TTL
- **THEN** the oldest or expired entry is dropped instead of growing without bound

#### Scenario: lookup failure

- **WHEN** an embedding call times out or fails while `failure-mode` is `BYPASS`
- **THEN** the request is served from the upstream and the lookup failure is
  counted
- **WHEN** the same failure occurs while `failure-mode` is `FAIL_REQUEST`
- **THEN** the request fails and no upstream call is opened

#### Scenario: distinguish reuse paths

- **WHEN** one request is served from an exact hit and another from a semantic hit
- **THEN** the counters report one exact hit and one semantic hit
