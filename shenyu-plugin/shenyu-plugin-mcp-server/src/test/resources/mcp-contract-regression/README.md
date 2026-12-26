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

# MCP contract evolution regression fixtures (#7935)

Synthetic, non-executable single-page `tools/list` fixtures. The original seven JSON files are
copied verbatim from [ChangeProof's public pilot](https://github.com/jajazpua/ChangeProof/tree/11bb0c33d70e0211e5649c27566da7069c0f0824/pilots/shenyu-7935)
(commit `11bb0c33d70e0211e5649c27566da7069c0f0824`, November 1, 2026).
This is not a live ShenYu capture. The original independent Python fixture
verifier passed 38 checks when run by @Aias00; this new Java test is separate.

## Cases

- `combined`: an existing optional `workspace_id` input becomes required
  (old requests may fail); output `status` enum expands to `paused`
  (potential break **only for strict/exhaustive old consumers**); and
  `readOnlyHint` changes (review metadata, not automatic schema break).
- `annotation_only`: schemas unchanged, annotation drift requires review.
- `key_order_only`: equivalent parsed JSON objects have no structural drift.
  This does not claim RFC 8785 canonicalization or semantic equivalence.
- `unsupported`: `allOf`/`not` composition must be `REQUIRES_REVIEW`,
  never an unconditional compatibility PASS.

The original `expected/structural_changes.json` gives literal RFC 6901
paths; `expected/compatibility.json` records directional expectations and
four request/output instances. The JUnit test checks exact structural differences,
instances with a deliberately narrow local evaluator, and review classifications.
The evaluator is **not a general JSON Schema validator** and rejects composition.

## Additional contract evolution cases

The following synthetic cases extend the fixture matrix requested in
[review 6383382546](https://github.com/apache/shenyu/pull/8309#pullrequestreview-6383382546).
They were authored for this contribution; they are not live captures or engine results.
The original seven JSON files and five test methods are preserved.

| Case | Change | Old clients to new tool | New clients to old tool |
| --- | --- | --- | --- |
| `removed_tool` | Remove `fixture_lookup`, preserve the other tool | Unavailable | Not asserted |
| `removed_input` | Remove optional `workspace_id` with `additionalProperties: false` | Breaking candidate | Compatible for this fixture |
| `input_enum_narrowed` | Remove `beta` from the input `query` enum | Breaking candidate | Compatible for this fixture |
| `incompatible_type` | Change required `query` from nonempty string to nonnegative integer | Breaking candidate | Breaking candidate |
| `optional_input_added` | Add optional `limit` while retaining all old constraints | Compatible for this fixture | Breaking candidate |
| `open_input_removed` | Remove the optional field definition with `additionalProperties: true` | Compatible for this fixture | Breaking candidate |

Input compatibility means that every request accepted by the old schema is still
accepted by the new schema, with the named tool available. The reverse direction
is separate. For the incompatible type case, `"42"` and `42` are distinct values;
there is no coercion. The old `minLength` is removed and the new integer uses
`minimum: 0`. Removing an optional property only rejects that old argument in the
closed-schema case. With an open schema it relaxes the removed field's constraints.
The optional-addition and open-removal cases are controls against false positives.

`expected/evolution.json` is a portable, engine-independent manifest. It records
each before/after file, target tool name, literal structural paths, directional
expectations and request witnesses. Each breaking direction has a concrete
accepted-before/rejected-after witness (reversed for reverse compatibility).
Positive directions additionally rely on the exact isolated schema edits asserted
by the tests; a finite list of witnesses is not a general set-inclusion proof.

Tool removal is checked by name, including preservation of `fixture_health`.
That legacy tool has no `outputSchema`; the test must not invent one. Changed-size
`tools` arrays are reported as the whole `/tools` path by this fixture diff helper.
The enum case has its own baseline so the original shared baseline stays unchanged.
Every non-removal case preserves the tool's output schema and other metadata.

The Java evaluator is intentionally limited to these small, flat, ASCII-string
and integral-JSON-number witnesses. It is not an implementation of all JSON Schema
numeric or string semantics. The JSON fixtures and manifest can also be consumed
by an independent Draft 2020-12 validator or a future compatibility implementation,
without a ChangeProof dependency in ShenYu.

## Review scope and follow-up

This remains a preparatory fixture contribution. Acceptance of that scope is still
being discussed in [comment 7792429456](https://github.com/apache/shenyu/pull/8309#issuecomment-7792429456).
Passing these tests validates the authored fixtures and their local test helper;
it does not establish that ShenYu implements or enforces contract compatibility.
This PR does not complete #7935's acceptance criteria.

If maintainers accept the separate fixture contribution, the follow-up is to feed
these same snapshots into ShenYu's production snapshot/diff/compatibility API once
that API exists, assert its observed structural changes and directional verdicts,
and keep these fixture checks as independent input validation. Runtime pinning,
unavailability behavior, generation consistency, permissions and invocation behavior
need separate tests against that implementation. If maintainers prefer combined
delivery, these fixtures can accompany that implementation instead.

The additions stay within contract evolution. They add no RFC 8785 canonicalizer,
number-format, escaping, Unicode-order or digest fixtures from
[PR #8481](https://github.com/apache/shenyu/pull/8481). The existing parsed-JSON
key-order check is retained without extending its scope.

## Run

From the ShenYu repository root:

```sh
./mvnw -pl :shenyu-plugin-mcp-server -am -Dtest=McpContractRegressionFixtureTest -Dsurefire.failIfNoSpecifiedTests=false test
```

On Windows PowerShell, use `./mvnw.cmd` in place of `./mvnw`.

Check that Surefire actually reports this class and all 12 tests, with no failures,
errors or skips; the no-specified-tests option also applies to dependency modules.
Checkstyle runs at `validate`. The `test` phase does not run the RAT license check;
run that separately when preparing a submission:

```sh
./mvnw -pl :shenyu-plugin-mcp-server apache-rat:check
```

No proprietary ChangeProof code, external CLI, credentials, live MCP calls, or
production state is required. This fixture does not test runtime pinning,
approvals, generation consistency, permissions, invocation semantics, rollback,
or arbitrary JSON Schema equivalence. Those are independent #7935 criteria.
