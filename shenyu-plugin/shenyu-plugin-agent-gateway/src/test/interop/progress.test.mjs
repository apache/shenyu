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

import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createServer } from 'node:http';
import { Readable } from 'node:stream';
import { pipeline } from 'node:stream/promises';
import test from 'node:test';
import { Client, StreamableHTTPClientTransport } from '@modelcontextprotocol/client';
import { createMcpHandler, McpServer } from '@modelcontextprotocol/server';

// Drive the published SDK over loopback before coupling this protocol contract to the gateway.
test('two progress notifications reach the client before the remote tool may finish', { timeout: 10000 }, async () => {
    const receivedBoth = Promise.withResolvers();
    const allowCompletion = Promise.withResolvers();
    const updates = [];
    let dispatches = 0;
    let finished = false;
    const handler = createMcpHandler(() => {
        const server = new McpServer({ name: 'progress-fixture', version: '1' });
        server.registerTool('report', { description: 'Controlled report generator' }, async ({ mcpReq }) => {
            dispatches++;
            const token = mcpReq._meta?.progressToken;
            if (token !== undefined) {
                for (const progress of [1, 2]) {
                    await mcpReq.notify({ method: 'notifications/progress', params: { progressToken: token, progress, total: 3 } });
                }
                await allowCompletion.promise;
            }
            finished = true;
            return { content: [{ type: 'text', text: 'report ready' }] };
        });
        return server;
    }, { legacy: 'reject', responseMode: 'sse', keepAliveMs: 0 });

    const server = createServer(async (req, res) => {
        try {
            const request = new Request('http://127.0.0.1' + req.url, {
                method: req.method, headers: req.headers,
                body: req.method === 'POST' ? Readable.toWeb(req) : undefined, duplex: 'half'
            });
            const response = await handler.fetch(request);
            res.writeHead(response.status, Object.fromEntries(response.headers));
            if (response.body) await pipeline(Readable.fromWeb(response.body), res);
            else res.end();
        } catch (error) {
            res.destroy(error);
        }
    });
    server.listen(0, '127.0.0.1');
    await once(server, 'listening');
    const endpoint = new URL('http://127.0.0.1:' + server.address().port + '/mcp');
    const client = new Client({ name: 'progress-client', version: '1' }, { versionNegotiation: { mode: { pin: '2026-07-28' } } });
    try {
        await client.connect(new StreamableHTTPClientTransport(endpoint));
        const result = client.callTool({ name: 'report', arguments: {} }, {
            timeout: 4000, onprogress: event => {
                updates.push([event.progress, event.total]);
                if (updates.length === 2) receivedBoth.resolve();
            }
        });
        await Promise.race([receivedBoth.promise, result.then(() => assert.fail('result arrived before both notifications'))]);
        assert.equal(finished, false);
        assert.deepEqual(updates, [[1, 3], [2, 3]]);
        allowCompletion.resolve();
        assert.deepEqual((await result).content, [{ type: 'text', text: 'report ready' }]);
        assert.equal(dispatches, 1);
        assert.deepEqual((await client.callTool({ name: 'report', arguments: {} })).content, [{ type: 'text', text: 'report ready' }]);
        assert.equal(dispatches, 2);
        assert.equal(updates.length, 2);
    } finally {
        allowCompletion.resolve();
        await client.close();
        await handler.close();
        server.closeAllConnections();
        await new Promise(resolve => server.close(resolve));
    }
});
