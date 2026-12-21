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

# AI usage ledger

Source: [SPEC-9078001](https://github.com/apache/shenyu/issues/9078#issuecomment-7666945815)

## Requirement: Attribute usage and fixed-price estimates to distinct AI attempts

When enabled, the ledger MUST count each retained upstream attempt once, keep logical summaries and revaluations separate, and preserve usage provenance. Estimates MUST retain the applicable price revision and currency. Missing usage or prices MUST remain distinguishable from reported zero. Collection MUST be bounded and exclude payloads and credentials. HTTP exports MUST enforce the server-authorized scope.

### Scenario: Retry and fallback

- **WHEN** a primary attempt and a fallback both report usage and one event is delivered twice
- **THEN** the retained summary counts each distinct attempt once and does not add the logical record again.

### Scenario: Incomplete pricing

- **WHEN** an attempt lacks a matching price or final quantity
- **THEN** the summary reports the unknown contribution separately from known subtotals.

### Scenario: Price revision

- **WHEN** an operator revalues a retained attempt
- **THEN** the original estimate remains attributable to its original revision and currency.

### Scenario: Scoped export

- **WHEN** an authenticated principal is granted access to one tenant
- **THEN** the export excludes other tenants and unattributed rows.

### Scenario: Bounded retention

- **WHEN** a query reaches the 1000-row store limit
- **THEN** the result marks the retained view incomplete.
