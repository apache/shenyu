<!-- Link an open maintainer-accepted (`status: accepted`) issue below.
     Use Fixes #NUMBER only when the issue is fully resolved; use Related to #NUMBER for partial work. -->
Related to #NUMBER

## Problem and change

<!-- Explain the trigger and resulting behavior, material choices, compatibility
     and limitations. Link issues and any required unmerged PRs. Keep small
     changes brief. Use Fixes only when the issue is fully resolved. -->

<!-- Declare who opened this PR and whether AI helped. For AI-Assisted: yes,
     add Coding-Agent and Model for each agent, describe what the AI did, and
     add an Agent context section. See AGENTS.md and
     docs/ai-assisted-contributions.md. -->
Submitted-By: human | coding-agent
AI-Assisted: yes | no

## Verification evidence

<!-- Paste real output you produced: the Maven wrapper commands and the Surefire
     summary (full logs in a collapsed <details> block), request/response logs,
     or a passing Actions run on your fork for Docker-based suites. Frontend
     changes need before/after screenshots or a recording. State checks not run. -->

## IssueSpec

<!-- Choose full or lightweight. Keep the metadata below as plain lines.
     See issue-spec/project/workflow.md for examples and maintainer classification.
     For lightweight, remove Proposal/Design/Implement/Specs/Tasks.
     For full, replace every reference and ID with the actual selected artifacts. -->
IssueSpec-Mode: full | lightweight
IssueSpec-Reason: describe the scope and why this mode applies
IssueSpec-Proposal: #NUMBER
IssueSpec-Design: #NUMBER
IssueSpec-Implement: #NUMBER
IssueSpec-Specs: SPEC-ID
IssueSpec-Tasks: TASK-ID
IssueSpec-Validation: describe checks, results and important checks not run

<!--
Thank you for proposing a pull request. This template will guide you through the essential steps necessary for a pull request.
-->
Make sure that:

- [ ] You have read the [contribution guidelines](https://shenyu.apache.org/community/contributor-guide) and the [AI-assisted contribution policy](https://github.com/apache/shenyu/blob/master/docs/ai-assisted-contributions.md).
- [ ] You have reviewed every line of the diff and can explain it without AI help.
- [ ] You submit test cases (unit or integration tests) that back your changes.
- [ ] New production code follows the code quality rules Q1-Q9 in `AGENTS.md` (no magic numbers, focused methods, reuse of existing utilities).
- [ ] Your local test passed `./mvnw clean install -Dmaven.javadoc.skip=true`.
