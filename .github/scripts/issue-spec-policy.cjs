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

const {createHash} = require('node:crypto');
const {execFile} = require('node:child_process');
const {readFileSync, writeFileSync} = require('node:fs');
const {join} = require('node:path');
const {promisify} = require('node:util');

const TOOL_REVISION = 'ab3e3944b052cc353ab4983c4a8a09e5e09fc2dc';
const POLICY_MODE = 'observe';
const TRIAGE_MODE = 'apply';
const CHECK_NAME = 'issue-spec-policy';
const BASE_BRANCH = 'master';
const PHASES = ['proposal', 'design', 'implement'];
const FIELDS = ['mode', 'reason', ...PHASES, 'specs', 'tasks', 'validation'];
const ACCEPTED_LABEL = 'status: accepted';
const NEEDS_ISSUE_LABEL = 'status: needs-issue';
const AWAITING_CONFIRMATION_LABEL = 'status: awaiting-issue-confirmation';
const REQUIRED_LABEL = 'issuespec:required';
const LIGHTWEIGHT_LABEL = 'issuespec:lightweight';
const EXEMPT_LABEL = 'issuespec:exempt';
const REJECTION_LABELS = ['status: invalid', 'status: wontfix', 'type: duplicate'];
const ISSUE_TRIGGER_LABELS = [ACCEPTED_LABEL, ...REJECTION_LABELS];
const EXEMPT_BOT_LOGINS = ['dependabot[bot]', 'renovate[bot]'];
const REMINDER_MARKER = '<!-- issue-spec-policy-reminder -->';
const MAX_LINKED_ISSUES = 20;
const exec = promisify(execFile);

function visibleLines(body, keepComments = false) {
    let text = String(body ?? '').replace(/\r\n?/g, '\n');
    if (!keepComments) text = text.replace(/<!--[\s\S]*?(?:-->|$)/g, '');
    let fence;
    return text.split('\n').filter(line => {
        const marker = line.match(/^\s{0,3}(`{3,}|~{3,})/);
        if (marker) {
            if (!fence) fence = marker[1];
            else if (marker[1][0] === fence[0] && marker[1].length >= fence.length) fence = undefined;
            return false;
        }
        return !fence && !/^(?: {4}|\t|>)/.test(line);
    });
}

function meaningful(value) {
    return Boolean(value && !/^(?:n\/a|none|todo|tbd|\.{3}|describe\b.*|list the actual\b.*)$/i.test(value.trim()));
}

function hasLabel(item, labelName) {
    const target = labelName.toLowerCase();
    return (item?.labels ?? []).some(label => String(label?.name ?? '').toLowerCase() === target);
}

function issueNumber(value, repo) {
    const escaped = (repo.owner + '/' + repo.repo).replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    const match = String(value ?? '').match(new RegExp('^(?:#|https://github\\.com/' + escaped + '/issues/)([1-9][0-9]*)$', 'i'));
    if (!match || !Number.isSafeInteger(Number(match[1]))) return null;
    return Number(match[1]);
}

function extractLinkedIssues(pr, repo) {
    const escaped = (repo.owner + '/' + repo.repo).replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    const refToken = '(?<![A-Za-z0-9_./-])(?:'
        + '(?:#|' + escaped + '#)([1-9][0-9]*)(?![0-9/#])'
        + '|https://github\\.com/' + escaped + '/issues/([1-9][0-9]*)(?:#issuecomment-[1-9][0-9]*)?(?![0-9/#])'
        + ')';
    const clausePattern = new RegExp(
        '\\b(?:fixes|fixed|fix|closes|closed|close|resolves|resolved|resolve|related(?:\\s+to)?|refs?)\\b[: \\t]*'
        + '(' + refToken + '(?:(?:[ \\t]*,[ \\t]*|[ \\t]+and[ \\t]+|[ \\t]+)' + refToken + ')*)',
        'gi',
    );
    const tokenPattern = new RegExp(refToken, 'gi');
    const found = [];
    const add = value => {
        const num = Number(value);
        if (Number.isSafeInteger(num) && num > 0 && !found.includes(num)) found.push(num);
    };
    const title = String(pr?.title ?? '');
    for (const match of title.matchAll(/\[ISSUE\s+#([1-9][0-9]*)\]/gi)) add(match[1]);
    for (const line of visibleLines(pr?.body)) {
        for (const match of line.matchAll(clausePattern)) {
            for (const token of match[1].matchAll(tokenPattern)) add(token[1] ?? token[2]);
        }
    }
    return found;
}

function parseMetadata(body, repo) {
    const fields = {};
    const findings = [];
    for (const line of visibleLines(body)) {
        const match = line.match(/^IssueSpec-([A-Za-z-]+):[ \t]*(.*?)\s*$/i);
        if (!match) continue;
        const key = match[1].toLowerCase();
        if (!FIELDS.includes(key)) findings.push('Unknown IssueSpec field: ' + key + '.');
        else if (Object.hasOwn(fields, key)) findings.push('Duplicate IssueSpec field: ' + key + '.');
        else fields[key] = match[2];
    }
    if (!['full', 'lightweight'].includes(fields.mode)) findings.push('Set IssueSpec-Mode to full or lightweight.');
    for (const field of ['reason', 'validation']) {
        if (!meaningful(fields[field])) findings.push('Fill IssueSpec-' + field + ' with the actual scope or verification.');
    }
    const phases = Object.fromEntries(PHASES.map(phase => [phase, issueNumber(fields[phase], repo)]));
    const ids = {};
    if (fields.mode === 'full') {
        for (const phase of PHASES) {
            if (!phases[phase]) findings.push('IssueSpec-' + phase + ' must reference an issue in this repository.');
        }
        if (new Set(Object.values(phases)).size !== PHASES.length) findings.push('Proposal, Design and Implement must be distinct issues.');
        for (const type of ['specs', 'tasks']) {
            const prefix = type === 'specs' ? 'SPEC' : 'TASK';
            ids[type] = (fields[type] ?? '').split(',').map(value => value.trim());
            if (ids[type].length > 100 || ids[type].some(id => !new RegExp('^' + prefix + '-[0-9]{3,}$').test(id))
                    || new Set(ids[type]).size !== ids[type].length) {
                findings.push('IssueSpec-' + type + ' must list distinct ' + prefix + ' IDs, separated by commas (maximum 100).');
            }
        }
    } else if (fields.mode === 'lightweight' && [...PHASES, 'specs', 'tasks'].some(field => Object.hasOwn(fields, field))) {
        findings.push('Remove artifact-reference fields for lightweight changes, or select full.');
    }
    return {fields, phases, ids, findings};
}

function lightweightPath(path) {
    if (/^(?:\.github|\.agents|\.claude|issue-spec)\//.test(path) || /(?:^|\/)(?:AGENTS|CLAUDE)\.md$/i.test(path)) return false;
    return /(?:^|\/)docs\//.test(path) || /(?:^|\/)README[^/]*\.md$/i.test(path)
        || /^[^/]+\.md$/i.test(path) || /\/src\/test\//.test(path);
}

function lightweightDiff(files) {
    return files.length > 0 && files.every(file => lightweightPath(file.filename)
        && (!file.previous_filename || lightweightPath(file.previous_filename)));
}

function isHighRiskPath(path) {
    return /^(?:\.github|actions|\.agents|\.claude|issue-spec|db|shenyu-spi)\//.test(path)
        || /^(?:\.asf\.yaml|pom\.xml)$/.test(path)
        || /(?:^|\/)(?:AGENTS|CLAUDE)\.md$/i.test(path)
        || /^shenyu-common\/src\/main\/java\/org\/apache\/shenyu\/common\/dto\//.test(path);
}

function touchesHighRiskPaths(files) {
    return files.some(file => isHighRiskPath(file.filename)
        || Boolean(file.previous_filename && isHighRiskPath(file.previous_filename)));
}

function isExemptFromIssueGate(pr, metadata) {
    if (EXEMPT_BOT_LOGINS.includes(String(pr?.user?.login ?? '').toLowerCase())) return true;
    if (hasLabel(pr, EXEMPT_LABEL)) return true;
    if (metadata?.fields?.mode === 'full') return true;
    return false;
}

function digest(value) {
    return createHash('sha256').update(JSON.stringify(value)).digest('hex');
}

function prIdentity(pr) {
    return {head: pr.head.sha, base: pr.base.sha, branch: pr.base.ref, state: pr.state,
        title: pr.title ?? '', body: pr.body ?? '', labels: pr.labels.map(label => label.name).sort()};
}

async function listAll(method, args, maxPages = 10) {
    const items = [];
    for (let page = 1; page <= maxPages; page++) {
        const {data} = await method({...args, per_page: 100, page});
        if (!Array.isArray(data)) throw new Error('Unexpected paginated API response.');
        items.push(...data);
        if (data.length < 100) return items;
    }
    throw new Error('API result exceeds the policy pagination bound; rerun after narrowing the change.');
}

function phaseIdentity(issue, phase, repo, expectedPredecessor) {
    if (issue.pull_request) throw new Error('The ' + phase + ' reference is a pull request, not an issue.');
    const lines = visibleLines(issue.body, true);
    const markers = lines.filter(line => /^\s*<!--\s*issue-spec:issue=/.test(line));
    const marker = markers[0]?.match(/^<!--\s*issue-spec:issue=(proposal|design|implement)\s+change=([^\s>]+)\s+version=1\s*-->$/);
    if (markers.length !== 1 || !marker || marker[1] !== phase) throw new Error('The ' + phase + ' issue needs one canonical version-1 phase marker.');
    if (expectedPredecessor) {
        const label = phase === 'design' ? 'Proposal' : 'Design';
        const links = visibleLines(issue.body).map(line => line.match(new RegExp('^\\s*-\\s*' + label + '\\s+Issue\\s*:\\s*(.*?)\\s*$', 'i'))).filter(Boolean);
        if (links.length !== 1 || issueNumber(links[0][1], repo) !== expectedPredecessor) {
            throw new Error('The ' + phase + ' issue must link the selected ' + label + ' predecessor.');
        }
    }
    return marker[2];
}

async function readPhases(github, repo, phases) {
    const inputs = [];
    for (const phase of PHASES) {
        const number = phases[phase];
        const {data: issue} = await github.rest.issues.get({...repo, issue_number: number});
        const previous = phase === 'design' ? phases.proposal : phase === 'implement' ? phases.design : null;
        const change = phaseIdentity(issue, phase, repo, previous);
        const comments = await listAll(github.rest.issues.listComments, {...repo, issue_number: number});
        inputs.push({number, change, body: issue.body, state: issue.state,
            comments: comments.map(comment => ({id: comment.id, body: comment.body, updated: comment.updated_at})).sort((a, b) => a.id - b.id)});
    }
    if (new Set(inputs.map(input => input.change)).size !== 1) throw new Error('The three phase issues belong to different changes.');
    return digest(inputs);
}

async function evaluateLinkedIssues(github, repo, pr, metadata) {
    const linkedIssues = extractLinkedIssues(pr, repo);
    if (isExemptFromIssueGate(pr, metadata)) {
        return {status: 'exempt', linkedIssues, findings: [], notes: []};
    }
    if (linkedIssues.length === 0) {
        return {
            status: 'needs-issue',
            linkedIssues: [],
            findings: ['Link a maintainer-accepted issue in the PR description (for example `Fixes #123` or `Related to #123`).'],
            notes: [],
        };
    }
    const awaitingIssues = [];
    const rejectedIssues = [];
    const closedIssues = [];
    const pullRequestRefs = [];
    const missingIssues = [];
    for (const num of linkedIssues.slice(0, MAX_LINKED_ISSUES)) {
        let issue;
        try {
            const response = await github.rest.issues.get({...repo, issue_number: num});
            issue = response.data;
        } catch (error) {
            if (error?.status === 404) {
                missingIssues.push(num);
                continue;
            }
            throw error;
        }
        if (!issue) {
            missingIssues.push(num);
            continue;
        }
        if (issue.pull_request) {
            pullRequestRefs.push(num);
            continue;
        }
        if (REJECTION_LABELS.some(label => hasLabel(issue, label))) {
            rejectedIssues.push(num);
            continue;
        }
        if (issue.state !== 'open') {
            closedIssues.push(num);
            continue;
        }
        if (hasLabel(issue, ACCEPTED_LABEL)) {
            const notes = [];
            const issueAuthor = String(issue.user?.login ?? '').toLowerCase();
            const prAuthor = String(pr.user?.login ?? '').toLowerCase();
            if (issueAuthor && prAuthor && issueAuthor === prAuthor) {
                notes.push('Linked issue #' + num + ' carries `' + ACCEPTED_LABEL + '` (note: opened by the PR author; ensure independent PR review).');
            }
            return {status: 'accepted', acceptedIssue: num, linkedIssues, findings: [], notes};
        }
        awaitingIssues.push(num);
    }
    if (awaitingIssues.length > 0) {
        return {
            status: 'awaiting-confirmation',
            awaitingIssues,
            linkedIssues,
            findings: ['Linked open issue ' + awaitingIssues.map(num => '#' + num).join(', ')
                + ' does not yet carry `' + ACCEPTED_LABEL + '`. Ask a maintainer (`triage+`) to confirm it with `/accept` or apply `' + ACCEPTED_LABEL + '`.'],
            notes: [],
        };
    }
    const reasons = [];
    if (rejectedIssues.length) reasons.push('rejected issue ' + rejectedIssues.map(num => '#' + num).join(', '));
    if (closedIssues.length) reasons.push('closed issue ' + closedIssues.map(num => '#' + num).join(', '));
    if (pullRequestRefs.length) reasons.push('pull request reference ' + pullRequestRefs.map(num => '#' + num).join(', '));
    if (missingIssues.length) reasons.push('not-found issue ' + missingIssues.map(num => '#' + num).join(', '));
    return {
        status: 'needs-issue',
        linkedIssues,
        rejectedIssues,
        closedIssues,
        pullRequestRefs,
        missingIssues,
        findings: ['No valid open `' + ACCEPTED_LABEL + '` issue is linked (' + reasons.join('; ') + '). Link an open maintainer-accepted issue.'],
        notes: [],
    };
}

async function getMaintainerClassification(github, repo, pr) {
    const comments = await listAll(github.rest.issues.listComments, {...repo, issue_number: pr.number});
    const candidates = comments.map(comment => ({comment, decisions: visibleLines(comment.body)
        .map(line => line.match(/^IssueSpec-Classification: (lightweight|full) ([a-f0-9]{40})$/)).filter(Boolean)}))
        .filter(item => item.decisions.length === 1 && item.decisions[0][2] === pr.head.sha)
        .sort((a, b) => b.comment.id - a.comment.id);
    if (candidates.length > 50) throw new Error('Too many classification candidates; no policy verdict.');
    const permissions = new Map();
    for (const {comment, decisions} of candidates) {
        const actor = comment.user?.login;
        if (!actor) continue;
        if (!permissions.has(actor)) {
            const {data} = await github.rest.repos.getCollaboratorPermissionLevel({...repo, username: actor});
            permissions.set(actor, ['write', 'maintain', 'admin'].includes(data.permission));
        }
        if (permissions.get(actor)) return decisions[0][1];
    }
    return null;
}

async function hasMaintainerClassification(github, repo, pr) {
    return await getMaintainerClassification(github, repo, pr) === 'lightweight';
}

async function discover({github, context, core}) {
    let numbers = [];
    if (context.eventName === 'workflow_run') {
        const run = context.payload.workflow_run;
        if (run.event === 'pull_request' && run.path === '.github/workflows/issue-spec-pr-update.yml') {
            // GitHub can omit pull_requests for fork runs. Resolve only the live PR
            // for this exact head; a delayed run must not select a newer revision.
            const source = run.head_repository;
            if (!Number.isSafeInteger(source?.id) || !source.owner?.login || !run.head_branch || !/^[a-f0-9]{40}$/.test(run.head_sha)) {
                throw new Error('Missing workflow run head identity.');
            }
            const pulls = await listAll(github.rest.pulls.list, {...context.repo, state: 'open', base: BASE_BRANCH,
                head: source.owner.login + ':' + run.head_branch}, 20);
            numbers = pulls.filter(pr => pr.head.repo?.id === source.id
                && pr.head.ref === run.head_branch && pr.head.sha === run.head_sha).map(pr => pr.number);
        }
    } else if (context.payload.pull_request) {
        numbers = [context.payload.pull_request.number];
    } else if (context.eventName === 'workflow_dispatch') {
        const number = Number(context.payload.inputs?.pull_request);
        if (!Number.isSafeInteger(number) || number <= 0) throw new Error('A positive pull_request number is required.');
        numbers = [number];
    } else if (context.payload.issue?.pull_request) {
        const body = (context.payload.comment?.body ?? '') + '\n' + (context.payload.changes?.body?.from ?? '');
        if (/IssueSpec-Classification:/i.test(body)) numbers = [context.payload.issue.number];
    } else if (context.payload.issue) {
        // Ordinary repository conversations do not cause a scan of every PR.
        const issue = context.payload.issue;
        const body = (issue.body ?? '') + '\n' + (context.payload.changes?.body?.from ?? '');
        const isPhaseIssue = /<!--\s*issue-spec:issue=/.test(body);
        const labelName = String(context.payload.label?.name ?? '').toLowerCase();
        const isIssueGateEvent = context.eventName === 'issues' && (
            ['closed', 'reopened'].includes(context.payload.action)
            || (['labeled', 'unlabeled'].includes(context.payload.action) && ISSUE_TRIGGER_LABELS.includes(labelName))
        );
        if (isPhaseIssue || isIssueGateEvent) {
            const pulls = await listAll(github.rest.pulls.list, {...context.repo, state: 'open', base: BASE_BRANCH}, 20);
            const matched = new Set();
            for (const pr of pulls) {
                if (isPhaseIssue && Object.values(parseMetadata(pr.body, context.repo).phases).includes(issue.number)) {
                    matched.add(pr.number);
                }
                if (isIssueGateEvent && extractLinkedIssues(pr, context.repo).includes(issue.number)) {
                    matched.add(pr.number);
                }
            }
            numbers = [...matched];
        }
    }
    if (numbers.length > 200) throw new Error('More than 200 affected PRs; use manual dispatch for bounded review.');
    core.setOutput('pull_requests', JSON.stringify(numbers));
    core.setOutput('has_targets', numbers.length > 0 ? 'true' : 'false');
    return numbers;
}

function statePath(directory, number) {
    if (!Number.isSafeInteger(number) || number <= 0) throw new Error('Invalid pull request number.');
    return join(directory, 'issue-spec-policy-' + number + '.json');
}

async function prepareAdvisory(args) {
    const eventHead = args.context.payload.pull_request.head.sha;
    if (!eventHead) throw new Error('Missing head SHA for the PR advisory.');
    return prepare({...args, eventHead});
}

async function prepare({github, context, core, directory, number, mode = POLICY_MODE, eventHead}) {
    if (!['observe', 'enforce'].includes(mode)) throw new Error('Unknown policy mode.');
    const path = statePath(directory, number);
    const {data: pr} = await github.rest.pulls.get({...context.repo, pull_number: number});
    if (pr.state !== 'open' || pr.base.ref !== BASE_BRANCH) {
        core.info('No policy evaluation for a closed PR or another target branch.');
        return;
    }
    if (eventHead && pr.head.sha !== eventHead) {
        throw new Error('The PR head has changed since this event. See the run for the latest commit.');
    }
    const metadata = parseMetadata(pr.body, context.repo);
    const state = {number, mode, pr: prIdentity(pr), metadata, findings: [...metadata.findings], notes: [], incomplete: false};
    if (!eventHead) {
        const {data: check} = await github.rest.checks.create({...context.repo, name: CHECK_NAME, head_sha: pr.head.sha,
            status: 'in_progress', external_id: 'issue-spec-pr-' + number,
            output: {title: 'Reading IssueSpec policy inputs', summary: 'Mode: ' + mode + '. This check does not approve or merge a PR.'}});
        state.checkId = check.id;
    }
    try {
        if (pr.changed_files >= 3000) throw new Error('The PR reaches GitHub file-list bounds; classify it manually after splitting the change.');
        const files = await listAll(github.rest.pulls.listFiles, {...context.repo, pull_number: number}, 30);
        if (files.length !== pr.changed_files) throw new Error('The changed-file listing is incomplete.');
        const required = hasLabel(pr, REQUIRED_LABEL);
        const exempt = !required && (EXEMPT_BOT_LOGINS.includes(String(pr.user?.login ?? '').toLowerCase()) || hasLabel(pr, EXEMPT_LABEL));
        const issueGate = await evaluateLinkedIssues(github, context.repo, pr, metadata);
        state.issueGate = issueGate;
        state.notes.push(...(issueGate.notes ?? []));
        state.findings.push(...(issueGate.findings ?? []));

        const highRisk = touchesHighRiskPaths(files);
        const hasLightweightLabel = hasLabel(pr, LIGHTWEIGHT_LABEL);
        state.needsClassification = metadata.fields.mode === 'lightweight' && !lightweightDiff(files) && !required && !exempt;
        if (metadata.fields.mode === 'lightweight') {
            if (required) {
                state.findings.push('Use full planning, or obtain maintainer classification for a behavior-preserving fix; issuespec:required always wins.');
            } else if (state.needsClassification) {
                const classification = await getMaintainerClassification(github, context.repo, pr);
                const labelAllowed = hasLightweightLabel && !highRisk && classification !== 'full';
                state.usedLightweightLabel = labelAllowed && classification !== 'lightweight';
                if (classification !== 'lightweight' && !labelAllowed) {
                    if (hasLightweightLabel && highRisk) {
                        state.findings.push('PR carries `' + LIGHTWEIGHT_LABEL + '` but touches high-risk paths; use full planning or exact-head `IssueSpec-Classification: lightweight <SHA>`.');
                    } else {
                        state.findings.push('Use full planning, or obtain maintainer classification (`/classify lightweight` or `IssueSpec-Classification: lightweight <SHA>`) for a behavior-preserving fix; issuespec:required always wins.');
                    }
                }
            }
        }
        if (metadata.fields.mode === 'full' && metadata.findings.length === 0) {
            state.specDigest = await readPhases(github, context.repo, metadata.phases);
        }
    } catch (error) {
        state.incomplete = true;
        state.findings.push(error.status ? 'GitHub input lookup failed (HTTP ' + error.status + '); no policy verdict.' : error.message);
    }
    writeFileSync(path, JSON.stringify(state), {mode: 0o600});
    core.setOutput('prepared', 'true');
    core.setOutput('needs_cli', state.specDigest && state.findings.length === 0 ? 'true' : 'false');
    core.setOutput('tool_revision', TOOL_REVISION);
    return state;
}

async function runTool(binary, args) {
    try {
        const {stdout} = await exec(binary, ['--profile', 'github', ...args], {timeout: 120000, maxBuffer: 2 * 1024 * 1024});
        return {code: 0, data: JSON.parse(stdout)};
    } catch (error) {
        if (Number.isInteger(error.code) && error.stdout) {
            try { return {code: error.code, data: JSON.parse(error.stdout)}; } catch { /* Report an invalid CLI response below. */ }
        }
        throw new Error('The pinned IssueSpec CLI failed, timed out, or returned invalid JSON; no policy verdict.');
    }
}

function validateArtifacts(metadata, status, artifacts) {
    const findings = [];
    if (status.ok !== true) findings.push('IssueSpec implement planning gate is not satisfied; inspect issue-spec status for blockers.');
    const selected = new Map();
    for (const artifact of artifacts) {
        if (selected.has(artifact.id)) findings.push('Duplicate active artifact: ' + artifact.id + '.');
        selected.set(artifact.id, artifact);
    }
    for (const id of metadata.ids.specs) {
        const artifact = selected.get(id);
        if (!artifact || artifact.type !== 'SPEC' || artifact.status !== 'confirmed') findings.push(id + ' is not an active confirmed SPEC.');
    }
    for (const id of metadata.ids.tasks) {
        const artifact = selected.get(id);
        if (!artifact || artifact.type !== 'TASK' || !['ready', 'in-progress', 'done'].includes(artifact.status)) {
            findings.push(id + ' is not an active ready/in-progress/done TASK.');
        }
    }
    const edges = status.relationships?.edges;
    if (!Array.isArray(edges)) findings.push('The pinned CLI did not return a relationship index.');
    else for (const spec of metadata.ids.specs) {
        if (!edges.some(edge => edge.kind === 'task-covers-spec' && metadata.ids.tasks.includes(edge.owner?.id) && edge.target?.id === spec)) {
            findings.push(spec + ' is not covered by a selected TASK.');
        }
    }
    return findings;
}

async function finish({github, context, core, directory, number, binary, tool = runTool}) {
    const state = JSON.parse(readFileSync(statePath(directory, number), 'utf8'));
    const {metadata} = state;
    try {
        if (state.specDigest && state.findings.length === 0) {
            const repo = context.repo.owner + '/' + context.repo.repo;
            const config = await tool(binary, ['workflow', 'validate', '--repo', repo, '--json']);
            if (config.code !== 0 || config.data.ok !== true) throw new Error('IssueSpec project configuration validation failed.');
            const phases = PHASES.flatMap(phase => ['--' + phase, String(metadata.phases[phase])]);
            const status = await tool(binary, ['status', '--repo', repo, ...phases, '--gate', 'implement', '--json']);
            if (status.code > 1 || typeof status.data.ok !== 'boolean') throw new Error('IssueSpec planning output is incomplete.');
            const artifacts = [];
            for (const phase of PHASES) {
                const result = await tool(binary, ['comment', 'list', '--repo', repo, '--issue', String(metadata.phases[phase]),
                    '--active-only', '--include-all-links', '--json']);
                if (result.code !== 0 || result.data.ok !== true || !Array.isArray(result.data.comments)) {
                    throw new Error('IssueSpec artifact lookup failed.');
                }
                artifacts.push(...result.data.comments);
            }
            state.findings.push(...validateArtifacts(metadata, status.data, artifacts));
        }
        const {data: current} = await github.rest.pulls.get({...context.repo, pull_number: number});
        if (digest(prIdentity(current)) !== digest(state.pr)) throw new Error('PR head, body, labels or base changed during validation; rerun.');
        if (state.needsClassification) {
            const classification = await getMaintainerClassification(github, context.repo, current);
            const labelStillValid = Boolean(state.usedLightweightLabel && hasLabel(current, LIGHTWEIGHT_LABEL) && classification !== 'full');
            if (classification !== 'lightweight' && !labelStillValid) {
                throw new Error('Current-head maintainer classification is absent or revoked; use full planning or request classification.');
            }
        }
        if (state.issueGate?.status === 'accepted') {
            const currentIssueGate = await evaluateLinkedIssues(github, context.repo, current, metadata);
            if (currentIssueGate.status !== 'accepted') {
                throw new Error('Linked issue acceptance changed during validation; rerun.');
            }
        }
        if (state.specDigest && await readPhases(github, context.repo, metadata.phases) !== state.specDigest) {
            throw new Error('IssueSpec inputs changed during validation; rerun.');
        }
    } catch (error) {
        state.incomplete = true;
        state.findings.push(error.status ? 'GitHub validation lookup failed (HTTP ' + error.status + '); rerun.' : error.message);
    }
    const valid = !state.incomplete && state.findings.length === 0;
    const conclusion = valid ? 'success' : state.mode === 'observe' ? 'neutral' : 'failure';
    const title = valid ? 'Planning policy satisfied' : state.mode === 'observe' ? 'Advisory: policy needs attention' : 'Planning policy not satisfied';
    const summary = [
        'Mode: ' + state.mode + '. Candidate: `' + state.pr.head + '`.',
        'IssueSpec revision: `' + TOOL_REVISION + '`.',
        state.specDigest ? 'Observed specification digest: `' + state.specDigest + '`.' : 'No full specification snapshot was validated.',
        ...(state.notes?.length ? ['', ...state.notes.map(note => '- Note: ' + note)] : []),
        '',
        ...(state.findings.length ? state.findings.map(finding => '- ' + finding) : ['Selected planning metadata passed.']),
        '',
        'This is not a test result, independent review, approval or merge-readiness receipt.',
        'See issue-spec/project/workflow.md for scope, examples and manual rerun instructions.',
    ].join('\n');
    if (state.checkId != null) {
        await github.rest.checks.update({...context.repo, check_run_id: state.checkId, status: 'completed',
            conclusion, output: {title, summary}});
    } else if (!valid) {
        core.warning(title + '. See the IssueSpec job summary.');
    }
    await core.summary.addHeading('IssueSpec policy #' + number + ' — ' + title).addRaw(summary).write();
    return {conclusion, findings: state.findings, incomplete: state.incomplete};
}

function parseTriageDryRun(value) {
    if (typeof value === 'boolean') return value;
    const normalized = String(value ?? '').trim().toLowerCase();
    if (normalized === 'true' || normalized === 'dry-run') return true;
    if (normalized === 'false' || normalized === 'apply') return false;
    return TRIAGE_MODE === 'dry-run';
}

async function ensureLabelState(github, repo, issueNumberValue, labelName, shouldHave, currentHas, dryRun = false) {
    if (shouldHave && !currentHas) {
        if (dryRun) return 'would-add';
        await github.rest.issues.addLabels({...repo, issue_number: issueNumberValue, labels: [labelName]});
        return 'added';
    }
    if (!shouldHave && currentHas) {
        if (dryRun) return 'would-remove';
        try {
            await github.rest.issues.removeLabel({...repo, issue_number: issueNumberValue, name: labelName});
            return 'removed';
        } catch (error) {
            if (error?.status === 404) return 'unchanged';
            throw error;
        }
    }
    return 'unchanged';
}

function buildReminderBody({pr, issueGate, metadataFindings, needsClassification, highRiskLightweight, requiredLightweight, removedLightweight}) {
    const items = [...(issueGate.findings ?? []), ...metadataFindings];
    if (requiredLightweight) {
        items.push('PR carries `' + REQUIRED_LABEL + '`, which always takes precedence over `IssueSpec-Mode: lightweight`.'
            + (removedLightweight ? ' Removed `' + LIGHTWEIGHT_LABEL + '`.' : ''));
    } else if (highRiskLightweight) {
        items.push('Removed `' + LIGHTWEIGHT_LABEL + '` because this PR modifies high-risk paths. Use full planning or request exact-head `IssueSpec-Classification: lightweight ' + pr.head.sha + '`.');
    } else if (needsClassification) {
        items.push('This PR modifies code outside docs/tests without maintainer lightweight classification. A maintainer (`write+`) can comment `/classify lightweight` (or `IssueSpec-Classification: lightweight ' + pr.head.sha + '`), or switch to `IssueSpec-Mode: full`.');
    }
    if (items.length === 0) return null;
    const steps = [];
    if (issueGate.status === 'needs-issue') {
        steps.push('- **Contributor**: Link an open maintainer-accepted issue in the PR description (e.g. `Fixes #123` or `Related to #123`). PRs carrying `' + NEEDS_ISSUE_LABEL + '` without updates are subject to stale cleanup.');
    } else if (issueGate.status === 'awaiting-confirmation') {
        steps.push('- **Maintainer (`triage+`)**: Comment `/accept` on ' + issueGate.awaitingIssues.map(num => '#' + num).join(', ') + ' (or apply `' + ACCEPTED_LABEL + '`) once the issue is confirmed.');
    }
    if (metadataFindings.length) {
        steps.push('- **Contributor**: Complete the `IssueSpec-*` fields in the PR description (see `issue-spec/project/workflow.md`).');
    }
    if (requiredLightweight) {
        steps.push('- **Contributor**: Switch to `IssueSpec-Mode: full` with linked Proposal, Design, Implement, SPEC, and TASK references (or ask a maintainer to remove `' + REQUIRED_LABEL + '` if full planning is not needed).');
    } else if (highRiskLightweight) {
        steps.push('- **Maintainer (`write+`)**: Comment `IssueSpec-Classification: lightweight ' + pr.head.sha + '` for this exact head, or switch to `IssueSpec-Mode: full`.');
    } else if (needsClassification) {
        steps.push('- **Maintainer (`write+`)**: Comment `/classify lightweight` on this PR if this is a behavior-preserving fix, or apply `' + REQUIRED_LABEL + '` to require full planning.');
    }
    return [
        REMINDER_MARKER,
        '### IssueSpec & Linked-Issue Policy Check',
        '',
        'Action needed for commit `' + pr.head.sha.slice(0, 7) + '`:',
        ...items.map(item => '- ' + item),
        '',
        '#### How to resolve',
        ...steps,
        '',
        '_This comment is updated automatically when the PR, linked issue labels, or maintainer classifications change._',
    ].join('\n');
}

async function syncTriage({github, context, core, number, dryRun = undefined}) {
    const isDryRun = parseTriageDryRun(dryRun);
    const {data: pr} = await github.rest.pulls.get({...context.repo, pull_number: number});
    if (pr.state !== 'open' || pr.base.ref !== BASE_BRANCH) {
        core.info('Skipping triage sync for a closed PR or another target branch.');
        return {skipped: true, dryRun: isDryRun};
    }
    const files = await listAll(github.rest.pulls.listFiles, {...context.repo, pull_number: number}, 30);
    const metadata = parseMetadata(pr.body, context.repo);
    const issueGate = await evaluateLinkedIssues(github, context.repo, pr, metadata);
    const required = hasLabel(pr, REQUIRED_LABEL);
    const exempt = !required && (EXEMPT_BOT_LOGINS.includes(String(pr.user?.login ?? '').toLowerCase()) || hasLabel(pr, EXEMPT_LABEL));
    const highRisk = touchesHighRiskPaths(files);
    const hasLightweightLabel = hasLabel(pr, LIGHTWEIGHT_LABEL);

    const removeStaleLightweight = hasLightweightLabel && (required || highRisk);
    const labelActions = {
        needsIssue: await ensureLabelState(github, context.repo, number, NEEDS_ISSUE_LABEL,
            issueGate.status === 'needs-issue', hasLabel(pr, NEEDS_ISSUE_LABEL), isDryRun),
        awaitingConfirmation: await ensureLabelState(github, context.repo, number, AWAITING_CONFIRMATION_LABEL,
            issueGate.status === 'awaiting-confirmation', hasLabel(pr, AWAITING_CONFIRMATION_LABEL), isDryRun),
        lightweight: removeStaleLightweight
            ? await ensureLabelState(github, context.repo, number, LIGHTWEIGHT_LABEL, false, true, isDryRun)
            : 'unchanged',
    };

    let needsClassification = false;
    if (metadata.fields.mode === 'lightweight' && !lightweightDiff(files) && !required && !exempt) {
        const classification = await getMaintainerClassification(github, context.repo, pr);
        const labelAllowed = hasLightweightLabel && !highRisk && classification !== 'full';
        needsClassification = classification !== 'lightweight' && !labelAllowed;
    }

    const requiredLightweight = metadata.fields.mode === 'lightweight' && required;
    const reminderBody = buildReminderBody({
        pr,
        issueGate,
        metadataFindings: metadata.findings,
        needsClassification,
        highRiskLightweight: hasLightweightLabel && highRisk && !required,
        requiredLightweight,
        removedLightweight: removeStaleLightweight,
    });
    const comments = await listAll(github.rest.issues.listComments, {...context.repo, issue_number: number});
    const existing = comments.find(comment => String(comment.body ?? '').includes(REMINDER_MARKER));
    let commentAction = 'none';
    if (reminderBody) {
        if (!existing) {
            if (isDryRun) commentAction = 'would-create';
            else {
                await github.rest.issues.createComment({...context.repo, issue_number: number, body: reminderBody});
                commentAction = 'created';
            }
        } else if (existing.body !== reminderBody) {
            if (isDryRun) commentAction = 'would-update';
            else {
                await github.rest.issues.updateComment({...context.repo, comment_id: existing.id, body: reminderBody});
                commentAction = 'updated';
            }
        }
    } else if (existing) {
        const resolvedBody = [
            REMINDER_MARKER,
            '### IssueSpec & Linked-Issue Policy Check',
            '',
            'All linked-issue and lightweight classification prerequisites are now satisfied for commit `' + pr.head.sha.slice(0, 7) + '`.',
        ].join('\n');
        if (existing.body !== resolvedBody) {
            if (isDryRun) commentAction = 'would-resolve';
            else {
                await github.rest.issues.updateComment({...context.repo, comment_id: existing.id, body: resolvedBody});
                commentAction = 'resolved';
            }
        }
    }
    if (isDryRun && core.summary) {
        const summary = [
            'Mode: `dry-run` (no PR labels or comments were modified).',
            '- Issue gate status: `' + issueGate.status + '`',
            '- Label actions: `needs-issue=' + labelActions.needsIssue + '`, `awaiting-confirmation=' + labelActions.awaitingConfirmation + '`, `lightweight=' + labelActions.lightweight + '`',
            '- Comment action: `' + commentAction + '`',
        ].join('\n');
        await core.summary.addHeading('IssueSpec triage dry-run #' + number).addRaw(summary).write();
    }
    return {
        skipped: false,
        dryRun: isDryRun,
        issueStatus: issueGate.status,
        needsClassification,
        requiredLightweight,
        removedStaleLightweight: removeStaleLightweight,
        labelActions,
        commentAction,
    };
}

module.exports = {
    TOOL_REVISION,
    POLICY_MODE,
    TRIAGE_MODE,
    ACCEPTED_LABEL,
    NEEDS_ISSUE_LABEL,
    AWAITING_CONFIRMATION_LABEL,
    REQUIRED_LABEL,
    LIGHTWEIGHT_LABEL,
    EXEMPT_LABEL,
    REJECTION_LABELS,
    REMINDER_MARKER,
    parseTriageDryRun,
    parseMetadata,
    issueNumber,
    extractLinkedIssues,
    lightweightDiff,
    isHighRiskPath,
    touchesHighRiskPaths,
    phaseIdentity,
    validateArtifacts,
    evaluateLinkedIssues,
    getMaintainerClassification,
    hasMaintainerClassification,
    discover,
    prepare,
    prepareAdvisory,
    finish,
    syncTriage,
    runTool,
};
