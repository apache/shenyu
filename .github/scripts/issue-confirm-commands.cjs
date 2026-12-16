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
    REJECTION_LABELS,
    extractLinkedIssues,
} = require('./issue-spec-policy.cjs');

const POLICY_WORKFLOW = 'issue-spec-policy.yml';
const DEFAULT_BRANCH = 'master';
const WRITE_ROLES = ['write', 'maintain', 'admin'];
const TRIAGE_ROLES = ['triage', ...WRITE_ROLES];
const MAX_DISPATCHED_PRS = 50;

function parseCommands(body) {
    const commands = [];
    let fence;
    for (const rawLine of String(body ?? '').split(/\r?\n/)) {
        const line = rawLine.trim();
        const marker = line.match(/^(`{3,}|~{3,})/);
        if (marker) {
            if (!fence) fence = marker[1];
            else if (marker[1][0] === fence[0] && marker[1].length >= fence.length) fence = undefined;
            continue;
        }
        if (fence) continue;
        const match = line.match(/^\/(accept|unaccept|confirm|unconfirm)$/i);
        if (match) {
            const name = match[1].toLowerCase();
            commands.push(name === 'confirm' ? 'accept' : name === 'unconfirm' ? 'unaccept' : name);
        }
    }
    return commands;
}

function hasLabel(issue, labelName) {
    const target = labelName.toLowerCase();
    return (issue?.labels ?? []).some(label => String(label?.name ?? '').toLowerCase() === target);
}

function isTriageCapability(data) {
    if (!data || typeof data !== 'object') return false;
    const flags = data.user?.permissions;
    if (flags && typeof flags === 'object') {
        return flags.admin === true || flags.maintain === true || flags.push === true || flags.triage === true;
    }
    const role = String(data.role_name ?? data.user?.role_name ?? '').toLowerCase();
    const perm = String(data.permission ?? '').toLowerCase();
    return WRITE_ROLES.includes(perm) || TRIAGE_ROLES.includes(role);
}

async function hasTriagePermission({context, github}, login) {
    if (!login) return false;
    const {data} = await github.rest.repos.getCollaboratorPermissionLevel({
        ...context.repo,
        username: login,
    });
    return isTriageCapability(data);
}

async function listOpenMasterPulls({context, github}) {
    const pulls = [];
    for (let page = 1; page <= 20; page++) {
        const {data} = await github.rest.pulls.list({
            ...context.repo,
            state: 'open',
            base: DEFAULT_BRANCH,
            per_page: 100,
            page,
        });
        pulls.push(...data);
        if (data.length < 100) break;
    }
    return pulls;
}

async function dispatchLinkedPrPolicies({context, github, core}, issueNumber) {
    const pulls = await listOpenMasterPulls({context, github});
    const targets = pulls
        .filter(pr => extractLinkedIssues(pr, context.repo).includes(issueNumber))
        .map(pr => pr.number)
        .slice(0, MAX_DISPATCHED_PRS);
    const ref = context.payload?.repository?.default_branch || DEFAULT_BRANCH;
    for (const number of targets) {
        await github.rest.actions.createWorkflowDispatch({
            ...context.repo,
            workflow_id: POLICY_WORKFLOW,
            ref,
            inputs: {pull_request: String(number)},
        });
        core.info(`Dispatched ${POLICY_WORKFLOW} for PR #${number} after issue #${issueNumber} update.`);
    }
    return targets;
}

async function run({context, github, core}) {
    const {action, issue, comment} = context.payload ?? {};
    if (action !== 'created' || !issue || issue.pull_request || !comment) {
        return {executed: false, reason: 'ignored-event'};
    }
    const commands = parseCommands(comment.body);
    if (!commands.length) {
        return {executed: false, reason: 'no-command'};
    }
    const actor = comment.user?.login;
    if (!await hasTriagePermission({context, github}, actor)) {
        core.info(`Ignoring issue confirmation command from unauthorized user ${actor ?? 'unknown'}.`);
        return {executed: false, reason: 'unauthorized'};
    }

    // Use the last command in the comment so contradictory lines resolve deterministically.
    const decision = commands[commands.length - 1];
    const {data: currentIssue} = await github.rest.issues.get({
        ...context.repo,
        issue_number: issue.number,
    });
    if (currentIssue.pull_request) {
        return {executed: false, reason: 'pull-request'};
    }

    if (decision === 'accept') {
        const rejected = REJECTION_LABELS.find(label => hasLabel(currentIssue, label));
        if (currentIssue.state !== 'open' || rejected) {
            const reason = currentIssue.state !== 'open'
                ? 'issue is not open'
                : `issue carries \`${rejected}\``;
            await github.rest.issues.createComment({
                ...context.repo,
                issue_number: issue.number,
                body: `Cannot mark #${issue.number} as \`${ACCEPTED_LABEL}\` because ${reason}.`,
            });
            return {executed: false, reason: 'ineligible'};
        }
        if (!hasLabel(currentIssue, ACCEPTED_LABEL)) {
            await github.rest.issues.addLabels({
                ...context.repo,
                issue_number: issue.number,
                labels: [ACCEPTED_LABEL],
            });
        }
        const selfNote = String(currentIssue.user?.login ?? '').toLowerCase() === actor.toLowerCase()
            ? ' (self-confirmed by issue author)'
            : '';
        await github.rest.issues.createComment({
            ...context.repo,
            issue_number: issue.number,
            body: `Issue confirmed by @${actor}${selfNote}; \`${ACCEPTED_LABEL}\` applied.`,
        });
    } else {
        if (hasLabel(currentIssue, ACCEPTED_LABEL)) {
            try {
                await github.rest.issues.removeLabel({
                    ...context.repo,
                    issue_number: issue.number,
                    name: ACCEPTED_LABEL,
                });
            } catch (error) {
                if (error?.status !== 404) throw error;
            }
        }
        await github.rest.issues.createComment({
            ...context.repo,
            issue_number: issue.number,
            body: `\`${ACCEPTED_LABEL}\` removed by @${actor}.`,
        });
    }

    await github.rest.reactions.createForIssueComment({
        ...context.repo,
        comment_id: comment.id,
        content: 'rocket',
    });
    const dispatched = await dispatchLinkedPrPolicies({context, github, core}, issue.number);
    return {executed: true, decision, dispatched};
}

module.exports = {parseCommands, dispatchLinkedPrPolicies, run};
