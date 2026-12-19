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
const sweep = require('./close-needs-issue.cjs');
const repo = {owner: 'apache', repo: 'shenyu'};
const NOW = Date.parse('2026-12-20T00:00:00Z');

function pr(number, labels, updatedAt, state = 'open', base = 'master') {
    return {
        number,
        state,
        base: {ref: base},
        labels: labels.map(name => ({name})),
        updated_at: updatedAt,
    };
}

function fixture(pulls) {
    const calls = [];
    const summaries = [];
    const endpoint = (name, result = {}) => async args => {
        calls.push({name, args: structuredClone(args)});
        return {data: structuredClone(typeof result === 'function' ? result(args) : result)};
    };
    const github = {rest: {
        pulls: {
            list: endpoint('list-pulls', pulls),
            update: endpoint('close-pr', {}),
        },
        issues: {createComment: endpoint('comment', {})},
    }};
    const core = {
        info: () => {},
        summary: {
            addHeading() { return this; },
            addRaw(value) { summaries.push(value); return this; },
            async write() {},
        },
    };
    return {
        calls,
        summaries,
        run: options => sweep.run({github, context: {repo}, core, now: NOW, ...options}),
    };
}

test('parses dryRun and staleDays safely', () => {
    assert.equal(sweep.parseDryRun(undefined), true);
    assert.equal(sweep.parseDryRun('true'), true);
    assert.equal(sweep.parseDryRun('anything'), true);
    assert.equal(sweep.parseDryRun('false'), false);
    assert.equal(sweep.parseDryRun(false), false);
    assert.equal(sweep.parseStaleDays('7'), 7);
    assert.throws(() => sweep.parseStaleDays('0'), /between 1 and 365/);
    assert.throws(() => sweep.parseStaleDays('abc'), /between 1 and 365/);
});

test('dry-run reports stale status: needs-issue PRs without closing and spares awaiting-confirmation/hold/exempt', async () => {
    const f = fixture([
        pr(1, ['status: needs-issue'], '2026-12-10T00:00:00Z'), // stale (10d) -> candidate
        pr(2, ['status: needs-issue'], '2026-12-18T00:00:00Z'), // fresh (2d) -> skip
        pr(3, ['status: needs-issue', 'hold'], '2026-12-01T00:00:00Z'), // held -> skip
        pr(4, ['status: needs-issue', 'issuespec:exempt'], '2026-12-01T00:00:00Z'), // exempt -> skip
        pr(5, ['status: awaiting-issue-confirmation'], '2026-12-01T00:00:00Z'), // waiting on maintainer -> skip
    ]);
    const result = await f.run({dryRun: true, staleDays: 7});
    assert.equal(result.dryRun, true);
    assert.deepEqual(result.candidates, [1]);
    assert.deepEqual(result.closed, []);
    assert.equal(result.needsIssueCount, 4);
    assert.equal(result.awaitingCount, 1);
    assert.equal(f.calls.filter(call => call.name === 'close-pr').length, 0);
    assert.equal(f.calls.filter(call => call.name === 'comment').length, 0);
    assert.match(f.summaries[0], /Mode: `dry-run`/);
});

test('enforce mode posts explanation comment and closes eligible stale status: needs-issue PRs', async () => {
    const f = fixture([
        pr(10, ['status: needs-issue'], '2026-12-12T00:00:00Z'),
        pr(11, ['status: awaiting-issue-confirmation'], '2026-12-01T00:00:00Z'),
    ]);
    const result = await f.run({dryRun: 'false', staleDays: '7'});
    assert.equal(result.dryRun, false);
    assert.deepEqual(result.closed, [10]);
    const comment = f.calls.find(call => call.name === 'comment');
    assert.equal(comment.args.issue_number, 10);
    assert.match(comment.args.body, /\/reopen/);
    const close = f.calls.find(call => call.name === 'close-pr');
    assert.equal(close.args.pull_number, 10);
    assert.equal(close.args.state, 'closed');
});

test('reports unsliced stale count and truncation notice when candidates exceed per-run cap', async () => {
    const pulls = Array.from({length: 55}, (_, index) =>
        pr(100 + index, ['status: needs-issue'], '2026-12-01T00:00:00Z'));
    const f = fixture(pulls);
    const result = await f.run({dryRun: true, staleDays: 7});
    assert.equal(result.totalCandidates, 55);
    assert.equal(result.truncated, true);
    assert.equal(result.candidates.length, 50);
    assert.match(f.summaries[0], /Stale `status: needs-issue` candidates: 55 \(capped at 50 per run; 5 more deferred\)/);
});
