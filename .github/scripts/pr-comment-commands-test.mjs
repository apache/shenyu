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

// Run with: node --test .github/scripts/pr-comment-commands-test.mjs
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {spawnSync} from 'node:child_process';
import {mkdtempSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {test} from 'node:test';

const require = createRequire(import.meta.url);
const root = resolve(new URL('../..', import.meta.url).pathname);
const {parseCommands, run} = require('./pr-comment-commands.cjs');
const repo = {owner: 'apache', repo: 'shenyu'};

function fixture(body, options = {}) {
    const calls = [];
    const failures = [];
    const context = {
        repo,
        payload: {
            action: options.action ?? 'created',
            issue: {number: 42, ...(options.issue ? {} : {pull_request: {}})},
            comment: {id: 123, body, user: {login: options.user ?? 'contributor'}},
        },
    };
    const endpoint = (name, result) => async args => {
        calls.push({name, args: JSON.parse(JSON.stringify(args))});
        if (options.fail === name) {
            throw new Error('API unavailable');
        }
        return {data: typeof result === 'function' ? result(args) : result};
    };
    const github = {rest: {
        pulls: {
            get: endpoint('get', {
                number: 42,
                state: options.state ?? 'open',
                user: {login: options.author ?? 'author'},
                head: {sha: options.headSha ?? '0123456789abcdef0123456789abcdef01234567',
                    ref: 'feature', repo: {id: 99}},
            }),
            update: endpoint('update', {}),
            createReview: endpoint('lgtm', {state: 'APPROVED'}),
            dismissReview: endpoint('unlgtm', {}),
            listReviews: () => {},
            listFiles: () => {},
        },
        issues: {
            createComment: endpoint('cc', {}),
            addLabels: endpoint('hold', []),
            removeLabel: endpoint('unhold', {}),
            addAssignees: endpoint('assign', args => ({
                assignees: (options.assigned ?? args.assignees).map(login => ({login})),
            })),
            removeAssignees: endpoint('unassign', {}),
        },
        repos: {getCollaboratorPermissionLevel: endpoint('permission', options.permissionResponse ?? {permission: options.permission ?? 'read'})},
        reactions: {createForIssueComment: endpoint('reaction', {})},
        actions: {
            listWorkflowRunsForRepo: () => {},
            getWorkflowRun: endpoint('get-run', {}),
            reRunWorkflowFailedJobs: endpoint('retest', {}),
            createWorkflowDispatch: endpoint('dispatch', {}),
        },
    }};
    github.paginate = async (method, args) => {
        const name = method === github.rest.pulls.listReviews
            ? 'list-reviews'
            : method === github.rest.pulls.listFiles
                ? 'list-files'
                : 'list-runs';
        calls.push({name, args});
        if (options.fail === 'paginate') {
            throw new Error('API unavailable');
        }
        if (name === 'list-files') {
            return options.files ?? [{filename: 'shenyu-plugin/Example.java'}];
        }
        return options.reviews ?? [];
    };
    const core = {
        info: () => {},
        warning: () => {},
        error: () => {},
        setFailed: message => failures.push(message),
    };
    return {
        calls,
        failures,
        context,
        run: allowedCommands => run({context, github, core, allowedCommands}),
    };
}

test('parses valid commands from prose and multiple lines', () => {
    assert.deepEqual(parseCommands([
        'Please take a look.',
        '/retest',
        '',
        '/hold',
        '/cc @Alice Bob @alice',
        '```',
        '/unhold',
        '```',
    ].join('\r\n')), [
        {name: 'retest'},
        {name: 'hold'},
        {name: 'cc', users: ['alice', 'bob']},
    ]);
});

test('ignores invalid, embedded, and argument-bearing commands', async () => {
    const f = fixture([
        'Please /hold',
        '/cc',
        '/lgtm please',
        '/hold\textra',
        '/unknown',
    ].join('\n'));
    await f.run();
    assert.deepEqual(f.calls, []);
});

test('executes multiple commands in source order and acknowledges each success', async () => {
    const f = fixture('/cc @Alice Bob\n/lgtm\n/hold\n/unhold');
    await f.run();
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'cc', 'reaction', 'lgtm', 'reaction', 'hold', 'reaction',
        'unhold', 'reaction']);
    assert.equal(f.calls[1].args.body, 'cc: @alice @bob');
    assert.equal(f.failures.length, 0);
});

test('processes the retest and hold combination from one comment', async () => {
    const f = fixture('Please check the failures.\n\n/retest\n/hold');
    await f.run();
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'list-runs', 'reaction', 'hold', 'reaction']);
    assert.equal(f.failures.length, 0);
});

test('filters commands when jobs have separate permission scopes', async () => {
    const f = fixture('/retest\n/hold');
    await f.run(['hold']);
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'hold', 'reaction']);
});

test('supports the reverse commands for labels, assignments, and approvals', async () => {
    const f = fixture('/assign @Alice\n/unassign @Alice\n/lgtm\n/unlgtm', {
        reviews: [{id: 456, state: 'APPROVED', body: 'Approved via /lgtm by @contributor.'}],
    });
    await f.run();
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'assign', 'reaction', 'unassign', 'reaction', 'lgtm',
        'reaction', 'list-reviews', 'unlgtm', 'reaction']);
    assert.equal(f.calls.at(-2).args.review_id, 456);
});

test('skips commands that do not match the pull request state', async () => {
    const closed = fixture('/hold\n/reopen', {state: 'closed', user: 'author'});
    await closed.run();
    assert.deepEqual(closed.calls.map(call => call.name), ['get', 'update', 'reaction']);

    const open = fixture('/reopen\n/hold');
    await open.run();
    assert.deepEqual(open.calls.map(call => call.name), ['get', 'hold', 'reaction']);
});

test('updates state between commands in the same comment', async () => {
    const f = fixture('/close\n/reopen', {user: 'author'});
    await f.run();
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'update', 'reaction', 'update', 'reaction']);
    assert.equal(f.calls[1].args.state, 'closed');
    assert.equal(f.calls[3].args.state, 'open');
});

test('continues processing other lines after a command failure', async () => {
    const f = fixture('/hold\n/unhold', {fail: 'hold'});
    await f.run();
    assert.deepEqual(f.calls.map(call => call.name), ['get', 'hold', 'unhold', 'reaction']);
    assert.match(f.failures[0], /\/hold: API unavailable/);
});

test('ignores edits and ordinary issues', async () => {
    for (const options of [{action: 'edited'}, {issue: true}]) {
        const f = fixture('/hold\n/lgtm', options);
        await f.run();
        assert.deepEqual(f.calls, []);
    }
});

const READ_PERMISSION_RESPONSE = {
    permission: 'read',
    role_name: 'read',
    user: {permissions: {admin: false, maintain: false, push: false, triage: false, pull: true}},
};
const TRIAGE_PERMISSION_RESPONSE = {
    permission: 'read',
    role_name: 'triage',
    user: {permissions: {admin: false, maintain: false, push: false, triage: true, pull: true}},
};
const WRITE_PERMISSION_RESPONSE = {
    permission: 'write',
    role_name: 'committers',
    user: {permissions: {admin: false, maintain: false, push: true, triage: true, pull: true}},
};

test('/classify requires write+ permission, guards high-risk paths, and dispatches policy refresh', async () => {
    const unauthorized = fixture('/classify lightweight', {permissionResponse: TRIAGE_PERMISSION_RESPONSE, user: 'author'});
    await unauthorized.run(['classify']);
    assert.deepEqual(unauthorized.calls.map(call => call.name), ['get', 'permission']);

    const light = fixture('/classify lightweight', {
        permissionResponse: WRITE_PERMISSION_RESPONSE,
        files: [{filename: 'shenyu-plugin/shenyu-plugin-proxy/src/main/java/Fix.java'}],
    });
    await light.run(['classify']);
    assert.deepEqual(light.calls.map(call => call.name), ['get', 'permission', 'list-files', 'unhold', 'hold', 'dispatch', 'reaction']);
    assert.deepEqual(light.calls[4].args.labels, ['issuespec:lightweight']);
    assert.equal(light.calls[5].args.inputs.pull_request, '42');

    const highRisk = fixture('/classify lightweight', {
        permissionResponse: WRITE_PERMISSION_RESPONSE,
        files: [{filename: '.github/workflows/ci.yml'}],
    });
    await highRisk.run(['classify']);
    assert.deepEqual(highRisk.calls.map(call => call.name), ['get', 'permission', 'list-files', 'cc']);
    assert.match(highRisk.calls[3].args.body, /IssueSpec-Classification: lightweight/);

    const fullMode = fixture('/classify full', {
        permissionResponse: {permission: 'write', role_name: 'maintain', user: {permissions: {admin: false, maintain: true, push: true, triage: true, pull: true}}},
    });
    await fullMode.run(['classify']);
    assert.deepEqual(fullMode.calls.map(call => call.name), ['get', 'permission', 'unhold', 'hold', 'dispatch', 'reaction']);
    assert.deepEqual(fullMode.calls[3].args.labels, ['issuespec:required']);
});

function runIssueManager(t, event, permissionResponse = READ_PERMISSION_RESPONSE) {
    const directory = mkdtempSync(join(root, '.pr-comment-test-'));
    t.after(() => rmSync(directory, {recursive: true, force: true}));
    const eventPath = join(directory, 'event.json');
    const responsePath = join(directory, 'permission.json');
    const logPath = join(directory, 'curl.log');
    writeFileSync(eventPath, JSON.stringify(event));
    writeFileSync(logPath, '');
    if (permissionResponse !== '__FAIL__') {
        writeFileSync(responsePath, typeof permissionResponse === 'string'
            ? permissionResponse
            : JSON.stringify(permissionResponse));
    }
    const harness = [
        'curl() {',
        '  printf "%s\\n" "$*" >> "$MOCK_CURL_LOG"',
        '  case "$*" in',
        '    *"/collaborators/"*"/permission"*)',
        '      if [ ! -f "$MOCK_PERMISSION_FILE" ]; then return 22; fi',
        '      cat "$MOCK_PERMISSION_FILE"',
        '      ;;',
        '  esac',
        '}',
        'export -f curl',
        'bash actions/scripts/issue-manager.sh',
    ].join('\n');
    const result = spawnSync('bash', ['-c', harness], {
        cwd: root,
        encoding: 'utf8',
        env: {
            ...process.env,
            GITHUB_TOKEN: 'test-token',
            GITHUB_EVENT_PATH: eventPath,
            GITHUB_REPOSITORY: 'apache/shenyu',
            MOCK_CURL_LOG: logPath,
            MOCK_PERMISSION_FILE: responsePath,
        },
    });
    assert.equal(result.status, 0, result.stderr);
    const requests = readFileSync(logPath, 'utf8').split('\n').filter(Boolean);
    return {requests, stderr: result.stderr};
}

test('legacy issue manager delegates PR commands and enforces collaborator permissions on issues', t => {
    const body = '/assign @alice\n/close\n/lgtm\n/cc @bob\n/hold\n/unhold\n/unlgtm';
    const prRun = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}, pull_request: {}},
        comment: {body: body + '\n/approve\n/lock\n/remove bug', user: {login: 'maintainer'}},
    }, WRITE_PERMISSION_RESPONSE);
    assert.equal(prRun.requests.length, 0);

    const triageRun = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {body, user: {login: 'triager'}},
    }, TRIAGE_PERMISSION_RESPONSE);
    const mutations = triageRun.requests.filter(request => !request.includes('/collaborators/'));
    assert.equal(triageRun.requests.filter(request => request.includes('/collaborators/')).length, 1);
    assert.equal(mutations.length, 7);
    assert.ok(mutations.some(request => request.includes('/labels') && request.includes('"lgtm"')));
    assert.ok(mutations.some(request => request.includes('/labels') && request.includes('"hold"')));
    assert.ok(mutations.some(request => request.includes('-X DELETE') && request.includes('/labels/hold')));
    assert.ok(mutations.some(request => request.includes('-X DELETE') && request.includes('/labels/lgtm')));

    const customTriage = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {body: '/hold\n/assign @alice', user: {login: 'custom-triager'}},
    }, {permission: 'read', role_name: 'shenyu-triagers', user: {permissions: {triage: true, push: false}}});
    assert.equal(customTriage.requests.filter(request => !request.includes('/collaborators/')).length, 2);

    const roleNameFallback = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {body: '/hold\n/approve', user: {login: 'triager'}},
    }, {permission: 'read', role_name: 'triage'});
    const fallbackMutations = roleNameFallback.requests.filter(request => !request.includes('/collaborators/'));
    assert.equal(fallbackMutations.length, 1);
    assert.ok(fallbackMutations[0].includes('"hold"'));
});

test('legacy issue manager blocks unauthorized commands, protected labels, and fenced code blocks', t => {
    const unauthorized = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {
            body: [
                '/assign',
                '/assign @other',
                '/approve',
                '/lgtm',
                '/hold',
                '/remove bug',
                '/close',
                '/lock',
                '/milestone 5',
                '/cc @bob',
            ].join('\n'),
            user: {login: 'contributor'},
        },
    }, READ_PERMISSION_RESPONSE);
    const unauthorizedMutations = unauthorized.requests.filter(request => !request.includes('/collaborators/'));
    assert.equal(unauthorizedMutations.length, 2);
    assert.ok(unauthorizedMutations.some(request => request.includes('/assignees') && request.includes('"contributor"')));
    assert.ok(unauthorizedMutations.some(request => request.includes('/comments') && request.includes('cc: @bob')));

    const authorClose = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'Author'}},
        comment: {body: '/close\n/reopen', user: {login: 'author'}},
    }, READ_PERMISSION_RESPONSE);
    assert.equal(authorClose.requests.length, 2);

    const triageRestricted = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {
            body: [
                '/approve',
                '/lock',
                '/remove status: accepted',
                '/remove status : proposal',
                '/remove issuespec:required',
                '/remove issue-spec/proposal',
                '/remove policy: unverified-ai',
                '/remove triage/confirmed',
                '/remove TRIAGE/needs-info',
                '/remove needs-issue',
                '/remove approved',
                '/remove APPROVED',
                '/triage',
                '/remove bug',
                '```',
                '/hold',
                '```',
            ].join('\n'),
            user: {login: 'triager'},
        },
    }, TRIAGE_PERMISSION_RESPONSE);
    const triageMutations = triageRestricted.requests.filter(request => !request.includes('/collaborators/'));
    assert.equal(triageMutations.length, 1);
    assert.ok(triageMutations[0].includes('-X DELETE') && triageMutations[0].includes('/labels/bug'));

    const writeAllowed = runIssueManager(t, {
        action: 'created',
        issue: {number: 42, user: {login: 'author'}},
        comment: {body: '/approve\n/remove approved\n/lock\n/remove status: accepted\n/remove triage/confirmed', user: {login: 'committer'}},
    }, WRITE_PERMISSION_RESPONSE);
    const writeMutations = writeAllowed.requests.filter(request => !request.includes('/collaborators/'));
    assert.equal(writeMutations.length, 3);
    assert.ok(writeMutations.some(request => request.includes('/labels') && request.includes('"approved"')));
    assert.ok(writeMutations.some(request => request.includes('-X DELETE') && request.includes('/labels/approved')));
    assert.ok(writeMutations.some(request => request.includes('/lock')));

    for (const invalidResponse of [
        '__FAIL__',
        'not-json',
        {permission: 'read', role_name: 'triage', user: {permissions: {triage: false, push: false}}},
        {permission: 'read', user: {permissions: {triage: 'true'}}},
    ]) {
        const failedLookup = runIssueManager(t, {
            action: 'created',
            issue: {number: 42, user: {login: 'author'}},
            comment: {body: '/hold\n/approve\n/remove bug', user: {login: 'committer'}},
        }, invalidResponse);
        const failedMutations = failedLookup.requests.filter(request => !request.includes('/collaborators/'));
        assert.equal(failedMutations.length, 0);
    }
});
