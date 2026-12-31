# ShenYu IssueSpec policy

This policy adds explicit planning for changes to behavior and public contracts.
The initial GitHub check is **advisory**: findings produce a neutral check, not
merge authorization. Existing tests, reviews and contribution requirements apply.

## Linked maintainer-accepted issue

Every non-exempt pull request targeting `master` should reference at least one
open issue in this repository (via `Fixes #123`, `Closes #123`, `Resolves #123`,
`Related to #123`, `Ref #123`, or `[ISSUE #123]` in the PR title) carrying the
maintainer-applied `status: accepted` label.

- Maintainers with `triage`, `write`, `maintain` or `admin` permission can
  confirm an open issue via the GitHub UI or by commenting `/accept` (or
  `/confirm`) on the issue, and revoke confirmation with `/unaccept` (or
  `/unconfirm`). These commands dispatch `issue-spec-policy` for open PRs
  referencing that issue.
- `full`-mode PRs with a confirmed SPEC, automated dependency bots
  (`dependabot[bot]`, `renovate[bot]`), and PRs carrying `issuespec:exempt` are
  exempt from the `status: accepted` check.
- Soft-landing triage labels are managed automatically by an isolated `triage`
  job in `issue-spec-policy.yml` alongside a single updatable reminder comment
  (triggered on PR updates via `workflow_run` from the empty-permission
  `issue-spec-pr-update.yml` signal and on linked-issue events, without
  bulk-scanning untouched historical PRs; set repository variable
  `ISSUESPEC_TRIAGE_DRY_RUN=true` or switch `TRIAGE_MODE` to `'dry-run'` to
  log planned triage actions without modifying PR labels or comments):
  - `status: needs-issue`: missing/unparseable issue reference, or linked only
    to closed/rejected (`status: invalid`, `status: wontfix`, `type: duplicate`)
    issues. During Stage 1 observation, `.github/workflows/close-needs-issue.yml`
    runs daily in `dry_run: true` mode (7-day threshold, respecting `hold`).
  - `status: awaiting-issue-confirmation`: linked to a valid open issue that
    does not yet carry `status: accepted` (never fast-closed by the 7-day sweep).

## Choose the scope

Use **full** for new capabilities or changes to public SPI, configuration
semantics, authorization, persistence/upgrade behavior or Admin-to-gateway
contracts. A full change has linked Proposal, Design and Implement issues, at
least one confirmed SPEC and an implementation TASK covering every SPEC selected
by the PR. Several focused PRs may implement one change; each names its own
SPEC/TASK subset. PROCESS is optional and does not require delegation.

Use **lightweight** for documentation, tests and fixes preserving the existing
contract. Describe the reason and verification. The checker automatically
recognizes ordinary documentation and `src/test/` changes. It conservatively
treats production, build, CI and agent/workflow instructions as requiring full
planning until a maintainer classifies a behavior-preserving change.

A maintainer with current write, maintain or admin permission may post a PR
comment containing `IssueSpec-Classification: lightweight <40-character-head-SHA>`
to classify such a change, or comment `/classify lightweight` to apply the
protected `issuespec:lightweight` label on non-high-risk diffs. The newest
authorized comment for that exact head wins; `IssueSpec-Classification: full <SHA>`
or `/classify full` (which applies `issuespec:required`) revokes the exception.
While `issuespec:lightweight` persists across follow-up review commits on
ordinary code paths, any diff touching high-risk paths (`.github/`, `actions/`,
`.asf.yaml`, `pom.xml`, `db/`, `shenyu-spi/`, shared `common/dto/`, `issue-spec/`,
or agent instruction files) requires full planning or an exact-head
`IssueSpec-Classification: lightweight <SHA>` comment; stale
`issuespec:lightweight` labels are automatically removed when a PR expands into
those paths. Editing/deleting classification comments triggers another check, and
missing history or permission evidence grants no exception.
The PR still needs a substantive reason and validation description.
The maintainer-managed `issuespec:required` label always takes precedence.
A new feature cannot qualify merely by being small. Classification is scoped
planning advice, not review approval.

The path classifier is conservative routing, not a semantic proof. Reviewers
check whether documentation or tests actually change a public contract and
require full planning when appropriate. Rename checks include both old and new
paths.

## PR metadata

Keep these fields as visible, unquoted lines outside code blocks and HTML
comments. Duplicate or unknown fields are errors. References may be `#123` or
exact `https://github.com/apache/shenyu/issues/123` URLs. The issue numbers below
are illustrative, not existing approved plans.

~~~text
IssueSpec-Mode: full
IssueSpec-Reason: Add resource permissions to the built-in identity adapters.
IssueSpec-Proposal: #1001
IssueSpec-Design: #1002
IssueSpec-Implement: #1003
IssueSpec-Specs: SPEC-1001001
IssueSpec-Tasks: TASK-1002001
IssueSpec-Validation: List the actual commands, results and important unrun checks.
~~~

For a lightweight change omit the five artifact-reference fields:

~~~text
IssueSpec-Mode: lightweight
IssueSpec-Reason: Correct a documentation link without changing the described behavior.
IssueSpec-Validation: Checked the target document and relative links; runtime tests not applicable.
~~~

The metadata is a ShenYu convention, not a new upstream IssueSpec command.
It states validation evidence for reviewers; the policy check cannot establish
that a claimed test ran or that a linked requirement describes the actual diff.
Never mark an existing PR template checkbox for a check that was not run.

Use a concrete PR title. For example, a bugfix description can state the trigger,
before/after behavior and the regression test actually executed. A documentation
PR can use one sentence describing the correction and its link/content checks.
Rewrite the title and body after scope changes rather than retaining abandoned
approaches. Link partial work with `Related to` and use `Fixes` only on completion.

## Tool and workflow ownership

The checked-in workflow pins upstream IssueSpec to
`ab3e3944b052cc353ab4983c4a8a09e5e09fc2dc`. Install this revision for compatible
local authoring:

The CLI requires Go 1.25 or newer. Its
[pinned source and authoring documentation](https://github.com/higress-group/issue-spec/tree/ab3e3944b052cc353ab4983c4a8a09e5e09fc2dc)
define the phase issues and typed comment formats.

~~~bash
go install github.com/higress-group/issue-spec/cmd/issue-spec@ab3e3944b052cc353ab4983c4a8a09e5e09fc2dc
issue-spec workflow validate --repo apache/shenyu --json
~~~

Before opening a full PR, check its linked plan with
`issue-spec status --repo apache/shenyu --proposal <number> --design <number> --implement <number> --gate implement --json`.
Each selected SPEC must be confirmed and carry a durable intent; each selected
TASK must be ready, in-progress or done and link to the SPEC's canonical comment
URL. A successful upstream status alone does not replace the PR's selected IDs.

Optional `issue-spec init --repo apache/shenyu --tools codex,claude --skip-labels`
installs generated skills. Review generated files before committing them.
Project-owned rules live here and in `AGENTS.md`; inspect
`workflow update --dry-run` before upgrading generated files. Installing the
CLI or selecting this workflow does not authorize publication, delegation,
approval or merge beyond the user's actual request.

At this revision `status` checks planning consistency, not delivery acceptance.
The old `review`, `verify` and `archive` writers are retired. Use project tests,
provider-native review and `durable-spec preview/apply/check` for their respective
purposes. Upstream documentation contains differing role guidance; ShenYu's
current agent may implement and self-test directly. Add delegation only when
authorized and useful.

## Advisory rollout and operations

`.github/workflows/issue-spec-policy.yml` reads scripts, configuration and the
pinned tool from the trusted default branch. It never checks out or executes
the candidate PR. On a pull request targeting `master`, the read-only
**IssueSpec advisory** job reports the evaluated head SHA and findings in the
workflow run summary. A completed job can have planning findings. GitHub may
require approval for fork workflows or withhold PR runs during a merge conflict.

In parallel, PR updates targeting `master` trigger the empty-permission
**IssueSpec PR update** workflow. On completion, `issue-spec-policy.yml` runs
`discover` and the isolated `triage` job (`issues: write` only, no Check Runs
write) to synchronize `status: needs-issue` / `status: awaiting-issue-confirmation`
labels and the single updatable reminder comment for active fork and
same-repository PRs while keeping `policy` skipped on `workflow_run`.

Manual dispatch with a PR number, maintainer classification comments and linked
phase/confirmation issue updates publish the advisory `issue-spec-policy` Check
Run on the current head and run `triage`. Full-plan results include a digest of
the observed phase data. If those inputs change during validation, the result is
inconclusive and must be rerun. API/tool errors also remain explicit rather than
passing as valid.

The check validates phase identity/predecessors, selected artifact presence and
TASK coverage in addition to upstream canonical/gate validation. It does not
require historical REVIEW/VERIFY objects, PROCESSes or a new approval receipt.
Durable-spec content belongs in the implementation PR and is reviewed with its
tests; the privileged policy job never applies or evaluates candidate code.

After this workflow lands on the default branch, exercise a same-repository PR,
a fork PR, documentation-only PR, a maintainer-classified fix and a full change.
Also test PR edits/pushes, removed or malformed SPECs, unresolved questions,
label removal, missing permissions and unavailable APIs. Existing PRs receive
advice during this observation period; they are not silently exempted later.
Checks triggered by GitHub's own workflow token may need manual dispatch because
GitHub suppresses some recursive events. No automatic merge-time atomicity with
mutable issue content is claimed.

Only after reviewing that evidence should a separate reviewed change set
`POLICY_MODE` to `enforce` and add `issue-spec-policy` to
`github.protected_branches.master.required_status_checks.contexts` in
`.asf.yaml`, preserving existing required checks. Confirm ASF synchronization
and the actual GitHub check name/source. Do not add a required context before
every PR can receive a result. Restore observe mode and remove the required
context together if rollback is needed.

Local checks:

~~~bash
node --test .github/scripts/issue-spec-policy-test.mjs
node --test .github/scripts/pr-comment-commands-test.mjs
node --test .github/scripts/issue-confirm-commands-test.mjs
node --test .github/scripts/close-needs-issue-test.mjs
node --test .github/scripts/test-ci-workflows.mjs
issue-spec workflow validate --repo apache/shenyu --json
~~~
