/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

/*
 * Opt-in cross-process regression for OpenAPI preview/apply -> WebSocket sync
 * -> KeyAuth -> Agent Gateway MCP (official TypeScript SDK) -> echo backend.
 *
 * Usage:
 *   node openapi-mcp-e2e.mjs \
 *     --admin-jar <path/to/shenyu-admin.jar> \
 *     --gateway-jar <path/to/shenyu-bootstrap.jar> \
 *     --sdk-root <path/with/node_modules/@modelcontextprotocol/client> \
 *     [--repo-root <path/to/shenyu/git/repo>] \
 *     [--expected-revision <full-commit-sha>] \
 *     [--expected-sdk-version <semver>] \
 *     [--report <path/to/evidence.json>]
 */

import assert from 'node:assert/strict';
import { execFileSync, spawn, spawnSync } from 'node:child_process';
import { randomBytes } from 'node:crypto';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { createServer as createNetServer } from 'node:net';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const DEFAULT_NAMESPACE_ID = '649330b6-c2d7-4edc-be8e-8a54df9eb385';
const DIVIDE_PLUGIN_ID = '5';
const KEY_AUTH_PLUGIN_ID = '40';
const AGENT_GATEWAY_PLUGIN_ID = '68';
const MCP_PROTOCOL_VERSION = '2026-07-28';
const KEY_HEADER = 'X-API-Key';
const RESERVED_SAMPLE = 'A&B 中文 /+?=%100';

function parseArgs(argv) {
    const options = {};
    for (let i = 0; i < argv.length; i += 2) {
        const flag = argv[i];
        const value = argv[i + 1];
        if (!flag?.startsWith('--') || value === undefined) {
            throw new Error(`Invalid argument near: ${flag}`);
        }
        options[flag.slice(2)] = value;
    }
    for (const required of ['admin-jar', 'gateway-jar', 'sdk-root']) {
        if (!options[required]) {
            throw new Error(`Missing required flag --${required}`);
        }
    }
    return options;
}

async function freePort() {
    return new Promise((res, rej) => {
        const srv = createNetServer();
        srv.unref();
        srv.on('error', rej);
        srv.listen(0, '127.0.0.1', () => {
            const addr = srv.address();
            srv.close(() => res(addr.port));
        });
    });
}

async function loadSdk(sdkRoot) {
    const resolvedRoot = resolve(sdkRoot);
    const pkgPath = join(resolvedRoot, 'node_modules', '@modelcontextprotocol', 'client', 'package.json');
    const pkg = JSON.parse(readFileSync(pkgPath, 'utf8'));
    const entry = pkg.exports?.['.']?.import ?? pkg.module ?? pkg.main;
    const entryPath = resolve(dirname(pkgPath), typeof entry === 'string' ? entry : (entry?.default ?? entry?.import));
    const mod = await import(pathToFileURL(entryPath).href);
    return {
        Client: mod.Client,
        StreamableHTTPClientTransport: mod.StreamableHTTPClientTransport,
        version: pkg.version
    };
}

function startEchoServer(requests, otherRequests) {
    const server = createServer(async (req, res) => {
        const chunks = [];
        for await (const chunk of req) {
            chunks.push(chunk);
        }
        const rawBody = Buffer.concat(chunks).toString('utf8');
        const url = new URL(req.url, 'http://127.0.0.1');
        let jsonBody = null;
        let jsonParseError = null;
        if (rawBody) {
            try {
                jsonBody = JSON.parse(rawBody);
            } catch (err) {
                jsonParseError = err.message;
            }
        }
        const record = {
            method: req.method,
            pathname: url.pathname,
            rawSearch: url.search,
            query: Object.fromEntries(url.searchParams.entries()),
            rawBody,
            jsonBody,
            jsonParseError,
            leakedAuth: req.headers.authorization !== undefined || req.headers[KEY_HEADER.toLowerCase()] !== undefined,
            leakedMcpName: req.headers['mcp-name'] !== undefined
        };
        if (url.pathname === '/orders/status') {
            requests.push(record);
        } else {
            otherRequests.push(record);
        }
        res.writeHead(200, { 'Content-Type': 'application/json; charset=utf-8' });
        res.end(JSON.stringify(record));
    });
    return new Promise((res, rej) => {
        server.on('error', rej);
        server.listen(0, '127.0.0.1', () => res({ server, port: server.address().port }));
    });
}

function spawnJava(name, jarPath, args, logPath) {
    const logStream = [];
    let spawnError = null;
    const child = spawn('java', ['-jar', resolve(jarPath), ...args], {
        stdio: ['ignore', 'pipe', 'pipe'],
        windowsHide: true
    });
    const append = chunk => {
        const text = chunk.toString('utf8');
        logStream.push(text);
        if (logStream.length > 200) {
            logStream.shift();
        }
    };
    child.stdout.on('data', append);
    child.stderr.on('data', append);
    child.on('error', err => {
        spawnError = err;
        append(`spawn error: ${err.message}\n`);
    });
    child.on('exit', () => {
        try {
            writeFileSync(logPath, logStream.join(''), 'utf8');
        } catch {
            // Best effort during cleanup.
        }
    });
    return { name, child, getSpawnError: () => spawnError, tail: () => logStream.slice(-30).join('') };
}

function resolveRepoRoot(explicitRoot) {
    const candidates = explicitRoot
        ? [resolve(explicitRoot)]
        : [resolve(dirname(fileURLToPath(import.meta.url)), '../../../../..'), process.cwd()];
    for (const candidate of candidates) {
        const probe = spawnSync('git', ['rev-parse', '--show-toplevel'], { cwd: candidate, encoding: 'utf8' });
        if (probe.status === 0 && probe.stdout.trim()) {
            return probe.stdout.trim();
        }
    }
    throw new Error(`Could not locate a git repository root from: ${candidates.join(', ')}. Pass --repo-root <path>.`);
}

function parseSingleTerminalSseJsonRpc(rawText) {
    const normalized = rawText.replace(/\r\n/g, '\n').replace(/\r/g, '\n').replace(/^\uFEFF/, '').trim();
    assert.ok(normalized.length > 0, 'Expected non-empty SSE response');
    const frames = normalized.split('\n\n');
    assert.equal(frames.length, 1, `Expected single terminal SSE frame, got ${frames.length}: ${normalized}`);
    const dataLines = [];
    for (const line of frames[0].split('\n')) {
        if (!line || line.startsWith(':') || line.startsWith('event:') || line.startsWith('id:') || line.startsWith('retry:')) {
            continue;
        }
        assert.ok(line.startsWith('data:'), `Unexpected SSE line in terminal frame: ${line}`);
        dataLines.push(line.slice(5).replace(/^ /, ''));
    }
    assert.ok(dataLines.length > 0, `SSE terminal frame contained no data payload: ${frames[0]}`);
    const payload = JSON.parse(dataLines.join('\n'));
    assert.equal(payload.jsonrpc, '2.0', `Expected JSON-RPC 2.0 envelope, got: ${JSON.stringify(payload)}`);
    assert.equal(payload.id, 'raw-1', `Unexpected JSON-RPC id: ${JSON.stringify(payload)}`);
    assert.equal(payload.error, undefined, `Expected terminal result, got error: ${JSON.stringify(payload)}`);
    assert.ok(payload.result && typeof payload.result === 'object', `Missing JSON-RPC result: ${JSON.stringify(payload)}`);
    return payload.result;
}

async function stopProcess(proc) {
    if (!proc || proc.child.exitCode !== null) {
        return { name: proc?.name, alreadyExited: true, exitCode: proc?.child.exitCode ?? null };
    }
    const exited = new Promise(res => proc.child.once('exit', (code, signal) => res({ code, signal })));
    proc.child.kill('SIGTERM');
    const timeout = new Promise(res => setTimeout(() => res(null), 10000));
    let outcome = await Promise.race([exited, timeout]);
    if (outcome === null && proc.child.exitCode === null) {
        proc.child.kill('SIGKILL');
        outcome = await Promise.race([exited, new Promise(res => setTimeout(() => res({ code: null, signal: 'TIMEOUT' }), 5000))]);
    }
    return { name: proc.name, alreadyExited: false, exitCode: outcome.code, signal: outcome.signal };
}

async function waitFor(description, check, timeoutMs = 90000, intervalMs = 500) {
    const started = Date.now();
    let lastError;
    while (Date.now() - started < timeoutMs) {
        try {
            const value = await check();
            if (value) {
                return { value, elapsedMs: Date.now() - started };
            }
        } catch (err) {
            if (err?.fatal) {
                throw err;
            }
            lastError = err;
        }
        await new Promise(res => setTimeout(res, intervalMs));
    }
    throw new Error(`Timed out waiting for ${description} after ${timeoutMs}ms${lastError ? `: ${lastError.message}` : ''}`);
}

function fatalError(message) {
    const err = new Error(message);
    err.fatal = true;
    return err;
}

async function adminJson(baseUrl, path, { method = 'GET', token, body } = {}) {
    const headers = { 'Content-Type': 'application/json' };
    if (token) {
        headers['X-Access-Token'] = token;
    }
    const response = await fetch(baseUrl + path, {
        method,
        headers,
        body: body === undefined ? undefined : JSON.stringify(body)
    });
    const json = await response.json();
    return { status: response.status, body: json };
}

async function createRuleAndFetchId(baseUrl, token, body) {
    const created = await adminJson(baseUrl, '/rule', { method: 'POST', token, body });
    assert.equal(created.body.code, 200, `create rule "${body.name}" failed: ${JSON.stringify(created.body)}`);
    const query = new URLSearchParams({
        selectorId: body.selectorId,
        name: body.name,
        currentPage: '1',
        pageSize: '20',
        namespaceId: body.namespaceId
    });
    const list = await adminJson(baseUrl, `/rule?${query.toString()}`, { token });
    assert.equal(list.body.code, 200, `query rule "${body.name}" failed: ${JSON.stringify(list.body)}`);
    const match = list.body.data?.dataList?.find(r => r.name === body.name && r.selectorId === body.selectorId);
    assert.ok(match?.id, `Could not locate created rule "${body.name}" in: ${JSON.stringify(list.body)}`);
    return match.id;
}

function openApiDoc(lookupSummary, includeOperations = true) {
    const paths = includeOperations ? {
        '/backend/orders': {
            parameters: [
                { name: 'id', in: 'query', required: true, schema: { type: 'string' } },
                { name: 'verbose', in: 'query', schema: { type: 'boolean' } }
            ],
            get: {
                operationId: 'lookup',
                summary: lookupSummary,
                responses: { '200': { description: 'OK' } }
            },
            post: {
                operationId: 'create',
                summary: 'Create an order',
                requestBody: {
                    required: true,
                    content: {
                        'application/json': {
                            schema: {
                                type: 'object',
                                properties: { name: { type: 'string' }, count: { type: 'integer' } },
                                required: ['name']
                            }
                        }
                    }
                },
                responses: { '200': { description: 'OK' } }
            }
        }
    } : {};
    return JSON.stringify({
        openapi: '3.0.3',
        info: { title: 'Orders', version: '1' },
        paths
    });
}

function createSdkClient(sdk, gatewayUrl, apiKey, onResponse) {
    const transport = new sdk.StreamableHTTPClientTransport(new URL(gatewayUrl), {
        fetch: async (input, init) => {
            const headers = new Headers(init?.headers);
            if (apiKey) {
                headers.set(KEY_HEADER, apiKey);
            }
            const response = await fetch(input, { ...init, headers });
            if (onResponse) {
                onResponse(response.clone());
            }
            return response;
        }
    });
    const client = new sdk.Client(
        { name: 'openapi-mcp-e2e', version: '1.0.0' },
        { versionNegotiation: { mode: { pin: MCP_PROTOCOL_VERSION } } }
    );
    return { client, transport };
}

function parseEchoFromToolResult(result) {
    assert.equal(result.isError, false, `Expected isError=false, got: ${JSON.stringify(result)}`);
    const text = result.content?.[0]?.text;
    assert.ok(text, `Missing text content in tool result: ${JSON.stringify(result)}`);
    const envelope = JSON.parse(text);
    assert.equal(envelope.httpStatus, 200, `Expected envelope.httpStatus=200, got: ${text}`);
    assert.ok(envelope.body && typeof envelope.body === 'object', `Missing envelope.body in: ${text}`);
    return envelope.body;
}

async function rawMcpPost(gatewayUrl, apiKey, rpcMethod, params = {}, extraHeaders = {}) {
    const headers = {
        'Content-Type': 'application/json',
        Accept: 'application/json, text/event-stream',
        'MCP-Protocol-Version': MCP_PROTOCOL_VERSION,
        'Mcp-Method': rpcMethod,
        ...extraHeaders
    };
    if (apiKey) {
        headers[KEY_HEADER] = apiKey;
    }
    const body = {
        jsonrpc: '2.0',
        id: 'raw-1',
        method: rpcMethod,
        params: {
            ...params,
            _meta: {
                'io.modelcontextprotocol/protocolVersion': MCP_PROTOCOL_VERSION,
                'io.modelcontextprotocol/clientCapabilities': {}
            }
        }
    };
    return fetch(gatewayUrl, { method: 'POST', headers, body: JSON.stringify(body) });
}

async function main() {
    const args = parseArgs(process.argv.slice(2));
    const repoRoot = resolveRepoRoot(args['repo-root']);
    const gitRevision = execFileSync('git', ['rev-parse', 'HEAD'], { cwd: repoRoot, encoding: 'utf8' }).trim();
    const expectedRevision = args['expected-revision'] ?? null;
    if (expectedRevision && gitRevision !== expectedRevision) {
        throw new Error(`Expected git revision ${expectedRevision}, got ${gitRevision}`);
    }
    const sdk = await loadSdk(args['sdk-root']);
    const expectedSdkVersion = args['expected-sdk-version'] ?? null;
    if (expectedSdkVersion && sdk.version !== expectedSdkVersion) {
        throw new Error(`Expected SDK version ${expectedSdkVersion}, got ${sdk.version}`);
    }
    const workDir = mkdtempSync(join(tmpdir(), 'shenyu-openapi-mcp-e2e-'));
    const h2Path = join(workDir, 'shenyu');
    const apiKey = randomBytes(18).toString('hex');
    const jwtSecret = randomBytes(32).toString('base64');
    const wsSyncToken = randomBytes(24).toString('hex');
    const echoRequests = [];
    const probeRequests = [];
    const syncConditions = [];
    const checks = [];
    let echo;
    let adminProc;
    let gatewayProc;
    let adminExit;
    let gatewayExit;
    let tempRemoved = false;

    const recordCheck = (name, detail = {}) => checks.push({ name, status: 'passed', ...detail });

    try {
        echo = await startEchoServer(echoRequests, probeRequests);
        const adminPort = await freePort();
        const gatewayPort = await freePort();
        const adminBase = `http://127.0.0.1:${adminPort}`;
        const gatewayUrl = `http://127.0.0.1:${gatewayPort}/agent`;

        adminProc = spawnJava('admin', args['admin-jar'], [
            `--server.port=${adminPort}`,
            '--server.address=127.0.0.1',
            '--spring.profiles.active=h2',
            `--spring.datasource.url=jdbc:h2:file:${h2Path.replaceAll('\\', '/')};MODE=MySQL;DB_CLOSE_DELAY=-1`,
            '--shenyu.sync.websocket.enabled=true',
            `--shenyu.sync.websocket.token=${wsSyncToken}`,
            `--shenyu.sync.websocket.allowOrigins=ws://127.0.0.1:${adminPort};ws://127.0.0.1:${gatewayPort};`,
            `--shenyu.jwt.secretKey=${jwtSecret}`
        ], join(workDir, 'admin.log'));

        const adminReady = await waitFor('admin HTTP readiness', async () => {
            if (adminProc.getSpawnError()) {
                throw fatalError(`Failed to spawn admin JVM: ${adminProc.getSpawnError().message}`);
            }
            if (adminProc.child.exitCode !== null) {
                throw fatalError(`Admin exited early (${adminProc.child.exitCode}):\n${adminProc.tail()}`);
            }
            const res = await fetch(`${adminBase}/platform/login`, {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ userName: 'admin', password: '123456' })
            });
            if (!res.ok) {
                return null;
            }
            const json = await res.json();
            return json?.code === 200 && json?.data?.token ? json.data.token : null;
        }, 120000);
        const token = adminReady.value;
        recordCheck('admin-startup-and-login', { elapsedMs: adminReady.elapsedMs });

        const enableRes = await adminJson(adminBase, '/namespace-plugin/enabledByNamespace', {
            method: 'POST',
            token,
            body: { namespaceId: DEFAULT_NAMESPACE_ID, ids: [DIVIDE_PLUGIN_ID, KEY_AUTH_PLUGIN_ID, AGENT_GATEWAY_PLUGIN_ID], enabled: true }
        });
        assert.equal(enableRes.body.code, 200, `Enable plugins failed: ${JSON.stringify(enableRes.body)}`);

        // KeyAuth selector + rule
        const keySel = await adminJson(adminBase, '/selector', {
            method: 'POST',
            token,
            body: {
                pluginId: KEY_AUTH_PLUGIN_ID, name: 'e2e-key-auth', matchMode: 0, type: 1, sort: 1,
                enabled: true, logged: false, continued: true, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
                selectorConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/agent' }]
            }
        });
        assert.equal(keySel.body.code, 200, `keyAuth selector failed: ${JSON.stringify(keySel.body)}`);
        const keyAuthSelectorId = keySel.body.data;
        const keyAuthRuleId = await createRuleAndFetchId(adminBase, token, {
            selectorId: keyAuthSelectorId, name: 'e2e-key-rule', matchMode: 0, sort: 1,
            enabled: true, logged: false, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
            handle: JSON.stringify({ keyName: KEY_HEADER, key: apiKey }),
            ruleConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/agent' }]
        });

        // Divide selector + rule pointing at echo backend
        const divSel = await adminJson(adminBase, '/selector', {
            method: 'POST',
            token,
            body: {
                pluginId: DIVIDE_PLUGIN_ID, name: 'e2e-divide', matchMode: 0, type: 0, sort: 1,
                enabled: true, logged: false, continued: true, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
                handle: JSON.stringify([{
                    upstreamHost: '127.0.0.1', protocol: 'http://', upstreamUrl: `127.0.0.1:${echo.port}`,
                    weight: 100, warmup: 10, status: true, timestamp: Date.now()
                }]),
                selectorConditions: []
            }
        });
        assert.equal(divSel.body.code, 200, `divide selector failed: ${JSON.stringify(divSel.body)}`);
        const divideSelectorId = divSel.body.data;
        const bindRes = await adminJson(adminBase, '/proxy-selector/binding', {
            method: 'POST',
            token,
            body: {
                selectorId: divideSelectorId,
                name: 'e2e-divide',
                pluginName: 'divide',
                type: 'local',
                props: '{}',
                listenerNode: '',
                handler: '',
                namespaceId: DEFAULT_NAMESPACE_ID,
                discovery: {
                    discoveryType: 'local',
                    serverList: '',
                    props: '{}'
                },
                discoveryUpstreams: [{
                    id: 'e2e-echo-upstream',
                    protocol: 'http://',
                    url: `127.0.0.1:${echo.port}`,
                    status: 0,
                    weight: 100,
                    props: '{}'
                }]
            }
        });
        assert.equal(bindRes.body.code, 200, `proxy-selector binding failed: ${JSON.stringify(bindRes.body)}`);
        const divideRuleId = await createRuleAndFetchId(adminBase, token, {
            selectorId: divideSelectorId, name: 'e2e-orders-route', matchMode: 0, sort: 1,
            enabled: true, logged: false, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
            handle: JSON.stringify({ loadBalance: 'random', retryStrategy: 'current', retry: 0, timeout: 3000 }),
            ruleConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/orders/status' }]
        });

        // AgentGateway selector + empty MCP rule (JSON mode)
        const agSel = await adminJson(adminBase, '/selector', {
            method: 'POST',
            token,
            body: {
                pluginId: AGENT_GATEWAY_PLUGIN_ID, name: 'e2e-agent', matchMode: 0, type: 1, sort: 1,
                enabled: true, logged: false, continued: true, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
                selectorConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/agent' }]
            }
        });
        assert.equal(agSel.body.code, 200, `agentGateway selector failed: ${JSON.stringify(agSel.body)}`);
        const agSelectorId = agSel.body.data;
        const initialHandle = JSON.stringify({
            trafficType: 'mcp',
            mcp: { allowedTools: [], httpTools: {}, responseMode: 'json' }
        });
        const agentRuleId = await createRuleAndFetchId(adminBase, token, {
            selectorId: agSelectorId, name: 'e2e-mcp-rule', matchMode: 0, sort: 1,
            enabled: true, logged: false, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
            handle: initialHandle,
            ruleConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/agent' }]
        });

        // Start Gateway with real WebSocket sync + KeyAuth identity binding
        gatewayProc = spawnJava('gateway', args['gateway-jar'], [
            `--server.port=${gatewayPort}`,
            '--server.address=127.0.0.1',
            `--shenyu.namespace=${DEFAULT_NAMESPACE_ID}`,
            `--shenyu.sync.websocket.urls=ws://127.0.0.1:${adminPort}/websocket`,
            `--shenyu.sync.websocket.token=${wsSyncToken}`,
            `--shenyu.sync.websocket.allowOrigin=ws://127.0.0.1:${gatewayPort}`,
            '--shenyu.heartbeat.enabled=false',
            '--shenyu.plugins.agent.gateway.enabled=true',
            '--shenyu.plugins.agent.gateway.security.key-auth.enabled=true',
            `--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].namespace-id=${DEFAULT_NAMESPACE_ID}`,
            `--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].selector-id=${keyAuthSelectorId}`,
            `--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].rule-id=${keyAuthRuleId}`,
            '--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].tenant=tenant-e2e',
            '--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].subject=openapi-e2e-agent',
            '--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].tool-grants[0]=lookup',
            '--shenyu.plugins.agent.gateway.security.key-auth.bindings[0].tool-grants[1]=create'
        ], join(workDir, 'gateway.log'));

        let lastDiscover = '';
        let wsSynced;
        try {
            wsSynced = await waitFor('gateway WebSocket sync convergence (MCP server/discover JSON-RPC result)', async () => {
                if (gatewayProc.getSpawnError()) {
                    throw fatalError(`Failed to spawn gateway JVM: ${gatewayProc.getSpawnError().message}`);
                }
                if (gatewayProc.child.exitCode !== null) {
                    throw fatalError(`Gateway exited early (${gatewayProc.child.exitCode}):\n${gatewayProc.tail()}`);
                }
                const res = await rawMcpPost(gatewayUrl, apiKey, 'server/discover');
                const text = await res.text();
                lastDiscover = `HTTP ${res.status}: ${text.slice(0, 400)}`;
                if (res.status !== 200) {
                    return false;
                }
                const json = JSON.parse(text);
                return json?.jsonrpc === '2.0' && json?.result !== undefined;
            }, 90000);
        } catch (err) {
            throw new Error(`${err.message}\nLast server/discover: ${lastDiscover}\n--- admin tail ---\n${adminProc.tail()}\n--- gateway tail ---\n${gatewayProc.tail()}`);
        }
        syncConditions.push({ step: 'initial-websocket-sync', condition: 'server/discover returns HTTP 200 with JSON-RPC 2.0 result', elapsedMs: wsSynced.elapsedMs });

        // KeyAuth negative check (ShenYu KeyAuthPlugin returns JSON code 401 on HTTP 200)
        const unauth = await rawMcpPost(gatewayUrl, null, 'server/discover');
        const unauthText = await unauth.text();
        let unauthJson = null;
        try {
            unauthJson = JSON.parse(unauthText);
        } catch {
            // Non-JSON response is acceptable only when HTTP status itself is 401/403.
        }
        assert.ok(
            unauth.status === 401 || unauth.status === 403 || unauthJson?.code === 401,
            `Expected unauthenticated request to be rejected, got HTTP ${unauth.status}: ${unauthText}`
        );
        assert.equal(echoRequests.length, 0, `Unexpected /orders/status requests: ${JSON.stringify(echoRequests)}`);
        assert.ok(
            probeRequests.every(r => r.method === 'GET' && r.pathname === '/e2e-divide/v3/api-docs'),
            `Unexpected non-probe requests: ${JSON.stringify(probeRequests)}`
        );
        recordCheck('key-auth-rejects-missing-key', { httpStatus: unauth.status, code: unauthJson?.code ?? null, probeRequests: probeRequests.map(r => `${r.method} ${r.pathname}`) });

        // Step A: Preview does NOT publish
        const mappings = [
            { method: 'GET', path: '/backend/orders', gatewayPath: '/orders/status', gatewayRuleId: divideRuleId, toolName: 'lookup' },
            { method: 'POST', path: '/backend/orders', gatewayPath: '/orders/status', gatewayRuleId: divideRuleId, toolName: 'create' }
        ];
        const previewReq1 = {
            namespaceId: DEFAULT_NAMESPACE_ID, ruleId: agentRuleId, sourceId: 'orders-v1',
            document: openApiDoc('Look up an order v1'), mappings
        };
        const preview1 = await adminJson(adminBase, '/agent-gateway/openapi/preview', { method: 'POST', token, body: previewReq1 });
        assert.equal(preview1.body.code, 200, `preview1 failed: ${JSON.stringify(preview1.body)}`);
        const revision1 = preview1.body.data.revision;
        assert.deepEqual(preview1.body.data.items.map(item => item.action).sort(), ['ADD', 'ADD']);

        const sdkA = createSdkClient(sdk, gatewayUrl, apiKey);
        try {
            await sdkA.client.connect(sdkA.transport);
            const listed = await sdkA.client.listTools();
            assert.deepEqual(listed.tools, [], 'Preview must not publish tools');
            recordCheck('preview-does-not-publish', { revision: revision1 });

            // Step B: Confirm publish
            const apply1 = await adminJson(adminBase, '/agent-gateway/openapi/apply', {
                method: 'POST', token,
                body: {
                    request: previewReq1, revision: revision1,
                    selected: ['GET /backend/orders', 'POST /backend/orders'],
                    confirmRemovals: false, acknowledgeCatalogLimit: true
                }
            });
            assert.equal(apply1.body.code, 200, `apply1 failed: ${JSON.stringify(apply1.body)}`);

            const pubSync = await waitFor('published tools synced over WebSocket', async () => {
                const res = await sdkA.client.listTools();
                return res.tools.length === 2 ? res.tools : null;
            }, 30000);
            syncConditions.push({ step: 'publish-sync', condition: 'listTools returns [create, lookup]', elapsedMs: pubSync.elapsedMs });
            assert.deepEqual(pubSync.value.map(t => t.name).sort(), ['create', 'lookup']);
            recordCheck('apply-publishes-and-discovers', { tools: pubSync.value.map(t => t.name).sort() });

            // Step C: GET / POST JSON calls with Chinese & reserved characters
            const getEcho = parseEchoFromToolResult(await sdkA.client.callTool({
                name: 'lookup', arguments: { id: RESERVED_SAMPLE, verbose: true }
            }));
            assert.equal(getEcho.method, 'GET', `Unexpected GET echo body: ${JSON.stringify(getEcho)}`);
            assert.equal(getEcho.pathname, '/orders/status');
            assert.equal(getEcho.query.id, RESERVED_SAMPLE);
            assert.equal(getEcho.query.verbose, 'true');
            assert.equal(getEcho.leakedAuth, false);
            assert.equal(getEcho.leakedMcpName, false);

            const postEcho = parseEchoFromToolResult(await sdkA.client.callTool({
                name: 'create', arguments: { id: RESERVED_SAMPLE, name: RESERVED_SAMPLE, count: 3 }
            }));
            assert.equal(postEcho.method, 'POST');
            assert.equal(postEcho.pathname, '/orders/status');
            assert.equal(postEcho.query.id, RESERVED_SAMPLE);
            assert.equal(postEcho.jsonBody.name, RESERVED_SAMPLE);
            assert.equal(postEcho.jsonBody.count, 3);
            assert.equal(postEcho.jsonBody.id, undefined);
            assert.equal(postEcho.leakedAuth, false);
            assert.equal(postEcho.leakedMcpName, false);
            recordCheck('json-get-post-utf8-reserved-and-header-isolation');

            // Step D: Update + stale preview rejection
            const previewReq2 = { ...previewReq1, document: openApiDoc('Look up an order v2') };
            const preview2 = await adminJson(adminBase, '/agent-gateway/openapi/preview', { method: 'POST', token, body: previewReq2 });
            assert.equal(preview2.body.code, 200);
            const revision2 = preview2.body.data.revision;
            assert.notEqual(revision2, revision1);

            const stale = await adminJson(adminBase, '/agent-gateway/openapi/apply', {
                method: 'POST', token,
                body: {
                    request: previewReq2, revision: revision1,
                    selected: ['GET /backend/orders'], confirmRemovals: false, acknowledgeCatalogLimit: true
                }
            });
            assert.notEqual(stale.body.code, 200, 'Stale preview revision must be rejected');
            recordCheck('stale-preview-rejected', { code: stale.body.code });

            const apply2 = await adminJson(adminBase, '/agent-gateway/openapi/apply', {
                method: 'POST', token,
                body: {
                    request: previewReq2, revision: revision2,
                    selected: ['GET /backend/orders'], confirmRemovals: false, acknowledgeCatalogLimit: true
                }
            });
            assert.equal(apply2.body.code, 200, `apply2 failed: ${JSON.stringify(apply2.body)}`);
            const updateSync = await waitFor('updated tool description synced', async () => {
                const res = await sdkA.client.listTools();
                const lookup = res.tools.find(t => t.name === 'lookup');
                return lookup?.description === 'Look up an order v2';
            }, 30000);
            syncConditions.push({ step: 'update-sync', condition: 'lookup description equals "Look up an order v2"', elapsedMs: updateSync.elapsedMs });
            recordCheck('update-description-synced');

            // Switch rule responseMode to SSE while preserving published httpTools & allowedTools
            const ruleDetail = await adminJson(adminBase, `/rule/${agentRuleId}`, { token });
            assert.equal(ruleDetail.body.code, 200);
            const currentHandle = JSON.parse(ruleDetail.body.data.handle);
            currentHandle.mcp.responseMode = 'sse';
            const switchSse = await adminJson(adminBase, `/rule/${agentRuleId}`, {
                method: 'PUT', token,
                body: {
                    id: agentRuleId, selectorId: agSelectorId, name: 'e2e-mcp-rule', matchMode: 0, sort: 1,
                    enabled: true, logged: false, matchRestful: false, namespaceId: DEFAULT_NAMESPACE_ID,
                    handle: JSON.stringify(currentHandle),
                    ruleConditions: [{ paramType: 'uri', operator: '=', paramName: '/', paramValue: '/agent' }]
                }
            });
            assert.equal(switchSse.body.code, 200, `switch SSE failed: ${JSON.stringify(switchSse.body)}`);

            const sseSync = await waitFor('SSE responseMode synced', async () => {
                const res = await rawMcpPost(gatewayUrl, apiKey, 'tools/call',
                    { name: 'lookup', arguments: { id: RESERVED_SAMPLE, verbose: false } },
                    { 'Mcp-Name': 'lookup' });
                const ct = res.headers.get('content-type') ?? '';
                if (!ct.toLowerCase().startsWith('text/event-stream')) {
                    return null;
                }
                return await res.text();
            }, 30000);
            syncConditions.push({ step: 'sse-mode-sync', condition: 'Content-Type starts with text/event-stream', elapsedMs: sseSync.elapsedMs });
            const sseResult = parseSingleTerminalSseJsonRpc(sseSync.value);
            const sseProbeEcho = parseEchoFromToolResult(sseResult);
            assert.equal(sseProbeEcho.method, 'GET');
            assert.equal(sseProbeEcho.pathname, '/orders/status');
            assert.equal(sseProbeEcho.query.id, RESERVED_SAMPLE);
            assert.equal(sseProbeEcho.query.verbose, 'false');
            assert.equal(sseProbeEcho.leakedAuth, false);
            assert.equal(sseProbeEcho.leakedMcpName, false);

            // SDK GET/POST calls under SSE mode
            const sseGet = parseEchoFromToolResult(await sdkA.client.callTool({
                name: 'lookup', arguments: { id: RESERVED_SAMPLE, verbose: true }
            }));
            assert.equal(sseGet.query.id, RESERVED_SAMPLE);
            const ssePost = parseEchoFromToolResult(await sdkA.client.callTool({
                name: 'create', arguments: { id: RESERVED_SAMPLE, name: RESERVED_SAMPLE, count: 7 }
            }));
            assert.equal(ssePost.jsonBody.name, RESERVED_SAMPLE);
            assert.equal(ssePost.jsonBody.count, 7);
            recordCheck('single-terminal-sse-get-post-utf8-reserved');

            // Step E: 4-way concurrent smoke test
            const smokeInputs = [0, 1, 2, 3].map(i => `并发-${i}&=+?/${i}`);
            const smokeResults = await Promise.all(smokeInputs.map(val =>
                sdkA.client.callTool({ name: 'lookup', arguments: { id: val, verbose: true } }).then(parseEchoFromToolResult)
            ));
            for (let i = 0; i < smokeInputs.length; i++) {
                assert.equal(smokeResults[i].query.id, smokeInputs[i]);
            }
            recordCheck('four-way-concurrent-smoke', { count: smokeInputs.length });

            // Step F: Revoke tools
            const previewReq3 = {
                namespaceId: DEFAULT_NAMESPACE_ID, ruleId: agentRuleId, sourceId: 'orders-v1',
                document: openApiDoc('Orders empty', false), mappings: []
            };
            const preview3 = await adminJson(adminBase, '/agent-gateway/openapi/preview', { method: 'POST', token, body: previewReq3 });
            assert.equal(preview3.body.code, 200);
            const revision3 = preview3.body.data.revision;
            assert.deepEqual(preview3.body.data.items.map(item => item.action).sort(), ['REMOVE', 'REMOVE']);

            const unconfirmed = await adminJson(adminBase, '/agent-gateway/openapi/apply', {
                method: 'POST', token,
                body: {
                    request: previewReq3, revision: revision3,
                    selected: ['GET /backend/orders', 'POST /backend/orders'],
                    confirmRemovals: false, acknowledgeCatalogLimit: true
                }
            });
            assert.notEqual(unconfirmed.body.code, 200, 'Unconfirmed removals must be rejected');

            const apply3 = await adminJson(adminBase, '/agent-gateway/openapi/apply', {
                method: 'POST', token,
                body: {
                    request: previewReq3, revision: revision3,
                    selected: ['GET /backend/orders', 'POST /backend/orders'],
                    confirmRemovals: true, acknowledgeCatalogLimit: true
                }
            });
            assert.equal(apply3.body.code, 200, `apply3 revoke failed: ${JSON.stringify(apply3.body)}`);

            const revokeSync = await waitFor('revoked tools removed over WebSocket', async () => {
                const res = await sdkA.client.listTools();
                return res.tools.length === 0;
            }, 30000);
            syncConditions.push({ step: 'revoke-sync', condition: 'listTools returns []', elapsedMs: revokeSync.elapsedMs });

            const beforeCalls = echoRequests.length;
            const deniedCall = await rawMcpPost(gatewayUrl, apiKey, 'tools/call',
                { name: 'lookup', arguments: { id: 'after-revoke' } },
                { 'Mcp-Name': 'lookup' });
            assert.equal(deniedCall.status, 403);
            assert.equal(echoRequests.length, beforeCalls, 'Revoked tool must not reach echo backend');
            recordCheck('revoke-blocks-discovery-and-calls');
        } finally {
            await sdkA.client.close().catch(() => {});
        }
    } finally {
        gatewayExit = await stopProcess(gatewayProc);
        adminExit = await stopProcess(adminProc);
        if (echo?.server) {
            echo.server.closeAllConnections();
            await new Promise(res => echo.server.close(res));
        }
        try {
            rmSync(workDir, { recursive: true, force: true, maxRetries: 5, retryDelay: 500 });
            tempRemoved = !existsSync(workDir);
        } catch {
            tempRemoved = false;
        }
    }

    const gitDirty = execFileSync('git', ['--no-optional-locks', 'status', '--porcelain'], { cwd: repoRoot, encoding: 'utf8' }).length > 0;
    const javaProbe = spawnSync('java', ['-version'], { encoding: 'utf8' });
    const javaVersion = [javaProbe.stderr, javaProbe.stdout].join('\n').split(/\r?\n/)
        .find(line => /^(?:openjdk|java) version "/i.test(line)) ?? 'unknown';
    const failures = [];
    if (adminExit?.signal === 'TIMEOUT') {
        failures.push('Admin process termination timed out');
    }
    if (gatewayExit?.signal === 'TIMEOUT') {
        failures.push('Gateway process termination timed out');
    }
    if (!tempRemoved) {
        failures.push(`Temporary directory was not removed: ${workDir}`);
    }
    const report = {
        schemaVersion: 1,
        status: failures.length === 0 ? 'passed' : 'failed',
        recordedAt: new Date().toISOString(),
        shenyuRevision: gitRevision,
        workingTreeDirty: gitDirty,
        pinned: { expectedRevision, expectedSdkVersion },
        sdk: { package: '@modelcontextprotocol/client', version: sdk.version, protocol: MCP_PROTOCOL_VERSION },
        node: process.version,
        java: javaVersion,
        syncConditions,
        checks,
        failures,
        echoRequestCount: echoRequests.length,
        cleanup: { adminExit, gatewayExit, tempDirRemoved: tempRemoved }
    };
    if (args.report) {
        mkdirSync(dirname(resolve(args.report)), { recursive: true });
        writeFileSync(resolve(args.report), JSON.stringify(report, null, 2) + '\n', 'utf8');
    }
    console.log(JSON.stringify(report, null, 2));
    if (failures.length > 0) {
        throw new Error(`Post-run verification failed:\n- ${failures.join('\n- ')}`);
    }
}

main().catch(err => {
    console.error(err);
    process.exitCode = 1;
});
