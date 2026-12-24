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

# Plugin graph validation and initial execution

This candidate covers the runtime subset of [#7993](https://github.com/apache/shenyu/issues/7993).
The [design](../../../docs/plugin-graph-orchestration.md) and
[compatibility audit](../../../docs/plugin-graph-compatibility-audit.md) come from #7994.
Full IssueSpec confirmation is pending.

## Validation and compilation (#7995, #8018)

- **When** the entry is blank or absent, a reference is unknown, a CHOICE lacks a default,
  or a branch has no usable condition list or a mode outside AND (0) and OR (1),
  **then** compilation reports `GraphValidationException` with the offending field or node.
- **When** paths converge, **then** validation propagates the longest incoming path and the
  set of earlier plugin identities in topological order. A cycle produces a closed path
  of node IDs. Validation never needs to enumerate every path, even for a missing END.
- **When** several branches share a target, **then** all declared edges, including the default,
  consume the edge budget. Distinct successors keep first-occurrence order. Conditions count
  towards both the branch and graph budgets. Each bind uses its own immutable limits.
- **When** the input definition or a returned node changes after compilation, **then** the
  plan retains the original nodes, conditions and successors.

## Legacy import and content identity

Import sorts enabled plugins by configured sort, then uses runtime order where sort is
missing. Equal effective orders retain input order. Import and compilation leave execution
mode unchanged.

The importer hashes compact UTF-8 JSON arrays with SHA-256 and emits lowercase hex.
The root starts with schema version, namespace ID, graph ID, deployment binding (blank
becomes null) and entry ID, followed by node arrays sorted by node ID. Each node starts
with ID, type, plugin name, next, default target and required flag. Its branch arrays
follow in declaration order. Each branch starts with target and match mode, followed by
ordered arrays of parameter type, operator, parameter name and value. Revision and the
stored hash are excluded. Reordering nodes preserves the hash. Reordering distinct
branches changes it.

## Dispatch and continuation (#7996, #8013, #8015)

- **When** the gateway starts normally, **then** the handler uses the existing LEGACY
  cursor, including cache policy, dispatch guards, execution leases and request budgets.
  GRAPH requires explicit construction. Configuration and activation remain pending.
- **When** an explicit GRAPH subscription lacks a plan or its namespace, graph ID or
  required deployment binding differs, **then** it fails with 503 before invoking plugins.
  A graph execution error never restarts the legacy chain.
- **When** a plugin skips, **then** only its successor runs. Otherwise both paths call
  `before`, construct the plugin publisher and call `after` in a finally block. A wrapper
  encloses its downstream publisher through the selected branch and common suffix.
  Cancellation and errors propagate through that publisher. END leaves completion to the wrapper.
- **When** a graph continuation is subscribed twice, **then** the second use fails.
  This is the provisional policy for #8015. Each entry subscription gets fresh state.
  A fork starts at the entry of the pinned plan and enforces the recursion bound.

## Verification

`GraphValidatorTest`, `GraphCompilerTest`, `GraphTopologyTest` and `LegacyChainImporterTest`
cover the structural contract. `GraphRuntimeTest` compares hook order, exercises CHOICE,
errors, cancellation, repeated invocation and forks. The web handler, catalog and cache
tests cover the default path. Full security, wrapper placement and response ownership
admission must be addressed before production activation.
