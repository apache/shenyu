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
# AI-Assisted, Human-Driven Contributions

[中文版](ai-assisted-contributions-zh.md)

ShenYu does not prohibit AI tools (Claude, Cursor, Copilot and others). It does hold one baseline: **AI-assisted, human-driven**.

AI has made generating code cheap and made reviewing it more expensive. **A maintainer's time is worth far more than the cost of generating a patch.** Verification, understanding and accountability therefore remain entirely with the contributor and are not passed on to the community or to maintainers.

This policy works together with the [contributor guide](https://shenyu.apache.org/community/contributor-guide/), the IssueSpec policy in [`issue-spec/project/workflow.md`](../issue-spec/project/workflow.md) and the attribution rules in [`AGENTS.md`](../AGENTS.md). If a translation differs from this English text, this text applies.

## 0. Scope

- The policy applies to issues, pull requests, commits and review comments in this repository.
- "AI-assisted" means a generative tool produced or materially shaped code, tests, configuration, documentation, an issue or PR description, a review reply, or the analysis a change is based on. It includes agents that run commands or open issues and PRs from a contributor's account.
- The person whose account files the issue or PR is accountable for it, whether they typed it or an agent did.

## 1. Mandatory disclosure

- **Declare it truthfully.** Any issue or PR that used AI tools for ideation, coding, testing or writing the description must say so in the template and briefly describe what the AI did.
  - PRs use the fields defined in `AGENTS.md`: `Submitted-By`, `AI-Assisted`, `Coding-Agent`, `Model` and the **Agent context** section. Commits created by an agent carry the `Coding-Agent` and `Model` trailers.
  - Issues use the "AI assistance" field in the issue forms.
- **No concealment.** Hiding AI use, or presenting unverified AI output as human-written, leads to the issue or PR being closed and, depending on severity, to restrictions on further contributions.
- **Legal responsibility.** Follow the [ASF Generative Tooling Guidance](https://www.apache.org/legal/generative-tooling.html). You are responsible for checking that the terms of the tool you used are compatible with contributing under the Apache License 2.0, and for disclosing any third-party material in its output. If you later learn that output reproduced incompatibly licensed code, tell the PMC and `legal-private@apache.org`.

## 2. Issues: verify locally, no "remote" bug reports

- **Reproduce for real.** Bug reports must be based on something you actually ran. Do not feed code to an AI and file its guesses about "potential bugs" or generic architecture advice as issues.
- **Bring the evidence.** Include minimal reproduction steps, your environment (ShenYu version or commit, JDK, OS, and the database, sync and registry channels involved) and the **real error log or stack trace** you observed.
- **Hard-to-trigger defects.** For races, edge cases or failure paths that are impractical to trigger end to end, a minimal failing test or harness against a named commit, with its real output, is acceptable evidence. Reading code, by a human or an AI, is not evidence on its own.
- **One problem per issue, no bulk filing.** Search open and closed issues and open PRs first. Do not file batches of findings from scanners or AI audits; open one discussion with the list and let maintainers decide which ones deserve issues.
- **Security issues are never filed publicly.** Report them to `security@apache.org` as described in [`SECURITY.md`](../SECURITY.md), after checking the scope in [`SECURITY_MODEL.md`](../SECURITY_MODEL.md). This applies equally to findings produced by AI tools.
- **Feature requests** state the concrete user problem and the expected behavior, not an AI-generated design essay.

## 3. Pull requests: human-centered, show the evidence

Opening a PR means you personally vouch for the change. Every PR must meet these requirements:

- **Before you start.** Check that the issue is not assigned and has no open PR. Do not open a competing PR for claimed work; comment on the issue with new evidence instead. Features and contract changes need maintainer agreement first, as described in the IssueSpec policy.
- **Frontend changes include visual proof.** Before/after screenshots or a recording (GIF or video) showing that the UI and interaction behave as intended, and that the browser console shows no new errors.
- **Backend changes include run evidence.** The real output of the local unit or integration tests you ran (at least the Maven wrapper command and the Surefire summary, with the full log in a collapsed `<details>` block or attached), or real request/response logs for the affected endpoints, showing that the change works locally.
  - For the Docker-based `shenyu-integrated-test` and `shenyu-e2e` suites, a link to a passing Actions run on your fork is acceptable.
  - Never paste output you did not produce. A claimed result must be reproducible from the commands you list; a compile or `-DskipTests` build is not a test run.
- **Line-by-line self-review and personal involvement.**
  - Read every line of the `git diff` yourself before submitting. **If you cannot explain in your own words why a piece of code is written this way and what its boundary conditions are, do not submit it.**
  - Code review is a conversation between people. You must understand and answer review comments yourself. **Do not paste a maintainer's comments into an AI and post its reply, or apply its follow-up changes without understanding them.**

## 4. Infrastructure red line: do not touch `.github/` uninvited

- **No riders.** Feature, fix and documentation PRs **must not modify any file under `.github/`** (workflows, actions, templates, `CODEOWNERS` and so on).
- **No bypassing checks.** When CI fails, fix the code. **Do not change pipeline configuration, comment out or `@Disabled` tests, loosen assertions, lower coverage thresholds or switch off lint rules to make CI green.** This also covers check configuration outside `.github/`: `script/shenyu_checkstyle*.xml`, `.licenserc.yaml`, the RAT and JaCoCo settings in `pom.xml`, and the IssueSpec policy scripts. AI tools are particularly prone to these overreaching edits; check for them before you submit.
- **Discuss first, change second.** If the CI/CD pipeline genuinely needs fixing or improving, open an issue describing the plan, get explicit maintainer agreement, then submit it as a separate PR with a link to a passing Actions run.
- Infrastructure changes by committers through normal review and automated dependency updates are not affected.

## 5. Enforcement

To protect maintainers' time and the long-term health of the repository, maintainers may **close a PR or issue directly, without any obligation to give a detailed explanation**, in any of these cases:

1. "AI slop": content that was never run locally, or that does not even compile or pass basic tests.
2. Missing frontend screenshots or backend verification logs, or fabricated logs or test results.
3. Changes to `.github/` or weakening of CI checks without prior agreement.
4. Inability to explain the core logic during review, or persistent machine-generated replies.

To keep closures cheap and consistent, the closing maintainer applies one of these labels with a one-line comment pointing to the violated section:

| Label | Use for |
| --- | --- |
| `policy: unverified-ai` | Case 1 and case 4 |
| `policy: missing-evidence` | Case 2; may be reopened once the evidence is supplied |
| `policy: ci-change` | Case 3 |

**Accounts that repeatedly violate these rules, spam PRs or try to bypass security or quality checks will be blocked** in line with the [ASF Code of Conduct](https://www.apache.org/foundation/policies/conduct.html); the PMC may ask ASF Infra to block an account at the organization level.

## 6. Rules for coding agents

Coding agents follow these rules directly; `AGENTS.md` repeats them:

- Do not modify `.github/` or weaken any check unless the task is an agreed CI change.
- Run the checks you claim and paste their real output; never invent logs, stack traces, test results or benchmark numbers.
- Do not file issues from code scans, and do not bulk-file.
- Check that an issue is unclaimed before starting work on it.
- Do not post review replies or push follow-up changes on the contributor's behalf until the contributor has read and approved them.
