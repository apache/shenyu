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

import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {test} from 'node:test';

const require = createRequire(import.meta.url);
const confirm = require('./issue-confirm-commands.cjs');
const repo = {owner: 'apache', repo: 'shenyu'};

const PERMISSION_RESPONSES = {
    read: {permission: 'read', role_name: 'read', user: {permissions: {admin: false, maintain: false, push: false, triage: false, pull: true}}},
    triage: {permission: 'read', role_name: 'triage', user: {permissions: {admin: false, maintain: false, push: false, triage: true, pull: true}}},
    write: {permission: 'write', role_name: 'committers', user: {permissions: {admin: false, maintain: false, push: true, triage: true, pull: true}}},
    maintain: {permission: 'write', role_name: 'maintain', user: {permissions: {admin: false, maintain: true, push: true, triage: true, pull: true}}},
};

function fixture(body, options = {}) {
    const calls = [];
    const issue = {
        number: options.issueNumber ?? 201,
        state: options.state ?? 'open',
        user: {login: options.issueAuthor ?? 'reporter'},
        labels: (options.labels ?? []).map(name => ({name})),
        ...(options.isPr ? {pull_request: {}} : {}),
    };
    const pulls = options.pulls ?? [
        {number: 42, title: 'Fix bug', body: 'Fixes #201'},
        {number: 43, title: 'Other fix', body: 'Fixes #999'},
    ];
    const endpoint = (name, result) => async args => {
        calls.push({name, args: structuredClone(args)});
        return {data: structuredClone(typeof result === 'function' ? result(args) : result)};
    };
    const context = {
        repo,
        payload: {
            action: options.action ?? 'created',
            repository: {default_branch: 'master'},
            issue,
            comment: {id: 500, body, user: {login: options.actor ?? 'triager'}},
        },
    };
    const permissionData = options.permissionResponse
        ?? PERMISSION_RESPONSES[options.permission ?? 'triage']
        ?? PERMISSION_RESPONSES.read;
    const github = {rest: {
        repos: {getCollaboratorPermissionLevel: endpoint('permission', permissionData)},
        issues: {
            get: endpoint('get-issue', issue),
            addLabels: endpoint('add-labels', []),
            removeLabel: endpoint('remove-label', {}),
            createComment: endpoint('comment', {}),
        },
        pulls: {list: endpoint('list-pulls', pulls)},
        reactions: {createForIssueComment: endpoint('reaction', {})},
        actions: {createWorkflowDispatch: endpoint('dispatch', {})},
    }};
    const core = {info: () => {}, warning: () => {}};
    return {calls, run: () => confirm.run({context, github, core})};
}

test('parses /accept, /unaccept, /confirm, /unconfirm while ignoring fenced blocks', () => {
    assert.deepEqual(confirm.parseCommands([
        'Looks real.',
        '```',
        '/unaccept',
        '```',
        '/accept',
        '/confirm',
        '/unconfirm',
        '/accept extra',
    ].join('\n')), ['accept', 'accept', 'unaccept']);
});

test('triage+ maintainer can /accept an open issue and dispatch linked PR checks', async () => {
    const f = fixture('/accept', {permission: 'triage'});
    const result = await f.run();
    assert.equal(result.executed, true);
    assert.equal(result.decision, 'accept');
    assert.deepEqual(result.dispatched, [42]);
    assert.deepEqual(f.calls.find(call => call.name === 'add-labels').args.labels, ['status: accepted']);
    assert.equal(f.calls.filter(call => call.name === 'dispatch').length, 1);
    assert.equal(f.calls.find(call => call.name === 'dispatch').args.inputs.pull_request, '42');
    assert.equal(f.calls.find(call => call.name === 'reaction').args.content, 'rocket');
    assert.doesNotMatch(f.calls.find(call => call.name === 'comment').args.body, /self-confirmed/);
});

test('notes self-confirmation when the issue author accepts their own issue', async () => {
    const f = fixture('/confirm', {actor: 'reporter', issueAuthor: 'Reporter', permission: 'write'});
    const result = await f.run();
    assert.equal(result.executed, true);
    assert.match(f.calls.find(call => call.name === 'comment').args.body, /self-confirmed by issue author/);
});

test('unauthorized users and pull requests cannot run issue confirmation commands', async () => {
    const readUser = fixture('/accept', {permission: 'read'});
    assert.equal((await readUser.run()).reason, 'unauthorized');
    assert.equal(readUser.calls.filter(call => call.name !== 'permission').length, 0);

    const deniedFlags = fixture('/accept', {
        permissionResponse: {permission: 'read', role_name: 'triage', user: {permissions: {triage: false, push: false}}},
    });
    assert.equal((await deniedFlags.run()).reason, 'unauthorized');

    const onPr = fixture('/accept', {isPr: true, permission: 'write'});
    assert.equal((await onPr.run()).reason, 'ignored-event');
    assert.equal(onPr.calls.length, 0);
});

test('refuses /accept on closed or rejected issues', async () => {
    const closed = fixture('/accept', {state: 'closed'});
    assert.equal((await closed.run()).reason, 'ineligible');
    assert.equal(closed.calls.filter(call => call.name === 'add-labels').length, 0);

    const wontfix = fixture('/accept', {labels: ['status: wontfix']});
    assert.equal((await wontfix.run()).reason, 'ineligible');
    assert.equal(wontfix.calls.filter(call => call.name === 'add-labels').length, 0);
});

test('/unaccept removes status: accepted and refreshes linked PR checks', async () => {
    const f = fixture('/unaccept', {labels: ['status: accepted'], permission: 'maintain'});
    const result = await f.run();
    assert.equal(result.executed, true);
    assert.equal(result.decision, 'unaccept');
    assert.equal(f.calls.find(call => call.name === 'remove-label').args.name, 'status: accepted');
    assert.deepEqual(result.dispatched, [42]);
});
