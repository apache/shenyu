// Licensed to the Apache Software Foundation (ASF) under one or more
// contributor license agreements.  See the NOTICE file distributed with
// this work for additional information regarding copyright ownership.
// The ASF licenses this file to You under the Apache License, Version 2.0
// (the "License"); you may not use this file except in compliance with
// the License.  You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

const {
    ACCEPTED_LABEL,
    NEEDS_ISSUE_LABEL,
    AWAITING_CONFIRMATION_LABEL,
    EXEMPT_LABEL,
} = require('./issue-spec-policy.cjs');

const BASE_BRANCH = 'master';
const HOLD_LABEL = 'hold';
const DEFAULT_STALE_DAYS = 7;
const MILLIS_PER_DAY = 24 * 60 * 60 * 1000;
const MAX_CLOSES_PER_RUN = 50;

function hasLabel(pr, labelName) {
    const target = labelName.toLowerCase();
    return (pr?.labels ?? []).some(label => String(label?.name ?? '').toLowerCase() === target);
}

function parseDryRun(value) {
    if (typeof value === 'boolean') return value;
    const normalized = String(value ?? 'true').trim().toLowerCase();
    if (normalized === 'false') return false;
    return true;
}

function parseStaleDays(value) {
    const parsed = Number(value ?? DEFAULT_STALE_DAYS);
    if (!Number.isInteger(parsed) || parsed < 1 || parsed > 365) {
        throw new Error('stale_days must be an integer between 1 and 365.');
    }
    return parsed;
}

function isStaleNeedsIssuePr(pr, cutoffMillis) {
    if (pr.state !== 'open' || pr.base?.ref !== BASE_BRANCH) return false;
    if (!hasLabel(pr, NEEDS_ISSUE_LABEL)) return false;
    if (hasLabel(pr, HOLD_LABEL) || hasLabel(pr, EXEMPT_LABEL)) return false;
    const updatedMillis = Date.parse(pr.updated_at);
    if (!Number.isFinite(updatedMillis)) return false;
    return updatedMillis <= cutoffMillis;
}

async function listOpenMasterPulls({context, github}) {
    const pulls = [];
    for (let page = 1; page <= 20; page++) {
        const {data} = await github.rest.pulls.list({
            ...context.repo,
            state: 'open',
            base: BASE_BRANCH,
            per_page: 100,
            page,
        });
        pulls.push(...data);
        if (data.length < 100) break;
    }
    return pulls;
}

function buildCloseComment(staleDays) {
    return [
        `Closing this pull request automatically because it has carried \`${NEEDS_ISSUE_LABEL}\` without updates for ${staleDays} days.`,
        '',
        'To continue with this change:',
        `1. Open or locate an issue describing the problem and wait for a maintainer to apply \`${ACCEPTED_LABEL}\`.`,
        '2. Link that issue in the PR description (for example `Fixes #123` or `Related to #123`).',
        '3. Comment `/reopen` on this pull request to reopen it and re-run `issue-spec-policy`.',
    ].join('\n');
}

async function run({github, context, core, dryRun = true, staleDays = DEFAULT_STALE_DAYS, now = Date.now()}) {
    const isDryRun = parseDryRun(dryRun);
    const days = parseStaleDays(staleDays);
    const cutoffMillis = now - days * MILLIS_PER_DAY;
    const pulls = await listOpenMasterPulls({context, github});

    const needsIssueCount = pulls.filter(pr => hasLabel(pr, NEEDS_ISSUE_LABEL)).length;
    const awaitingCount = pulls.filter(pr => hasLabel(pr, AWAITING_CONFIRMATION_LABEL)).length;
    const allCandidates = pulls.filter(pr => isStaleNeedsIssuePr(pr, cutoffMillis));
    const candidates = allCandidates.slice(0, MAX_CLOSES_PER_RUN);
    const truncated = allCandidates.length > candidates.length;
    const closed = [];

    for (const pr of candidates) {
        if (isDryRun) {
            core.info(`[dry-run] Would close PR #${pr.number} (last updated ${pr.updated_at}).`);
            continue;
        }
        await github.rest.issues.createComment({
            ...context.repo,
            issue_number: pr.number,
            body: buildCloseComment(days),
        });
        await github.rest.pulls.update({
            ...context.repo,
            pull_number: pr.number,
            state: 'closed',
        });
        closed.push(pr.number);
        core.info(`Closed stale ${NEEDS_ISSUE_LABEL} PR #${pr.number}.`);
    }

    const truncationNote = truncated
        ? ` (capped at ${candidates.length} per run; ${allCandidates.length - candidates.length} more deferred)`
        : '';
    const summary = [
        `Mode: \`${isDryRun ? 'dry-run' : 'enforce'}\`. Threshold: \`${days}\` days.`,
        `Open \`${BASE_BRANCH}\` PRs scanned: ${pulls.length}.`,
        `- Carrying \`${NEEDS_ISSUE_LABEL}\`: ${needsIssueCount}`,
        `- Carrying \`${AWAITING_CONFIRMATION_LABEL}\` (not fast-closed): ${awaitingCount}`,
        `- Stale \`${NEEDS_ISSUE_LABEL}\` candidates: ${allCandidates.length}${truncationNote}`,
        `- Closed in this run: ${closed.length}`,
        ...(candidates.length ? ['', 'Candidates: ' + candidates.map(pr => '#' + pr.number).join(', ')] : []),
    ].join('\n');
    await core.summary.addHeading('Stale Needs-Issue PR Sweep').addRaw(summary).write();

    return {
        dryRun: isDryRun,
        staleDays: days,
        scanned: pulls.length,
        needsIssueCount,
        awaitingCount,
        totalCandidates: allCandidates.length,
        truncated,
        candidates: candidates.map(pr => pr.number),
        closed,
    };
}

module.exports = {
    HOLD_LABEL,
    DEFAULT_STALE_DAYS,
    parseDryRun,
    parseStaleDays,
    isStaleNeedsIssuePr,
    buildCloseComment,
    run,
};
