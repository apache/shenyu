# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements.  See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License.  You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# /// script
# requires-python = ">=3.12,<3.13"
# dependencies = ["fastmcp[tasks]==4.2.6", "fastmcp-tasks==4.2.6", "mcp==2.3.0"]
# ///
"""Probe a remote task owner over loopback HTTP using released MCP implementations."""

import asyncio
from collections import deque
from datetime import timedelta
import os
import time
from urllib.parse import urlsplit

import httpx2

from fastmcp import Client, FastMCP
from fastmcp.client.transports import StreamableHttpTransport
from fastmcp.server.auth.providers.jwt import StaticTokenVerifier
from fastmcp.server.dependencies import get_http_request
from fastmcp.utilities.tasks import TASKS_EXTENSION_ID, TaskConfig
from fastmcp.utilities.tests import run_server_async
from fastmcp_tasks import TasksExtension
from fastmcp_tasks.context import get_task_scope
from fastmcp_tasks.handlers import tasks_get
from fastmcp_tasks.client import ToolTask, call_tool_task
from mcp.shared.exceptions import MCPError


def loopback_client(**kwargs):
    return httpx2.AsyncClient(trust_env=False, **kwargs)


class ReportTasks(TasksExtension):
    """Test remote policy for fixed principals and one bounded report tool."""

    def __init__(self):
        super().__init__(url="memory://", execution_ttl=timedelta(seconds=5))
        self.active = {}
        self.lock = asyncio.Lock()
        self.windows = {}
        self.enabled = True
        self.clock = time.monotonic
        self.cancel_entered = asyncio.Event()
        self.events = deque(maxlen=128)

    def observe(self, request_id, task_id, status):
        # Join authorized exchanges by owner and task. RPC IDs need not be unique across clients.
        owner = get_task_scope()
        assert owner and request_id is not None
        if status == "accepted":
            invocation = get_http_request().headers["X-Probe-Invocation"]
        else:
            invocation = next(event[2] for event in self.events if event[:2] == (owner, task_id))
        self.events.append((owner, task_id, invocation, request_id, status))

    def allow(self, operation, limit):
        # Only authenticated, configured fixture principals can allocate buckets.
        key = (get_task_scope(), operation)
        window = self.windows.setdefault(key, deque())
        now = self.clock()
        while window and window[0] <= now - 1:
            window.popleft()
        if len(window) >= limit:
            raise MCPError(code=-32000, message="Rate limit")
        window.append(now)

    async def intercept_tool_call(self, params, context, call_next):
        async with self.lock:
            if not self.enabled or params.name != "report":
                raise MCPError(code=-32602, message="Unavailable")
            self.allow("submit", 8)
            owner = get_task_scope()
            if owner in self.active:
                try:
                    prior = await tasks_get(self.server, self.active[owner])
                except MCPError as error:
                    if error.error.code != -32602:
                        raise
                else:
                    if prior.status not in {"completed", "failed", "cancelled"}:
                        raise MCPError(code=-32000, message="Active task limit")
            receipt = await super().intercept_tool_call(params, context, call_next)
            self.active[owner] = receipt.task_id
            self.observe(context.request_id, receipt.task_id, "accepted")
            return receipt

    async def _handle_get(self, ctx, params):
        if not self.enabled:
            raise MCPError(code=-32602, message="Unavailable")
        self.allow("poll", 16)
        task = await super()._handle_get(ctx, params)
        status = task.status
        if status == "completed" and task.result.get("isError"):
            status = "tool-error"
        self.observe(ctx.request_id, task.task_id, status)
        return task

    async def _handle_cancel(self, ctx, params):
        if not self.enabled:
            raise MCPError(code=-32602, message="Unavailable")
        self.cancel_entered.set()
        response = await super()._handle_cancel(ctx, params)
        self.observe(ctx.request_id, params.task_id, "cancel-requested")
        return response


async def rejected(operation, code, message=None):
    try:
        await operation()
    except MCPError as error:
        assert error.error.code == code, error.error
        if message is not None:
            assert error.error.message == message, error.error
    else:
        raise AssertionError(f"expected MCP error {code}")


async def checkpoint(name):
    print("PROBE", name, flush=True)
    assert await asyncio.to_thread(input) == name


class ReportWork:
    def __init__(self):
        self.started = asyncio.Event()
        self.release = asyncio.Event()
        self.finished = asyncio.Event()
        self.stopped = asyncio.Event()
        self.calls = 0
        self.protocol_fault = False

    def hold_next(self):
        self.started.clear()
        self.finished.clear()
        self.release.clear()

    async def report(self, size: int = 12) -> str:
        self.calls += 1
        self.started.set()
        try:
            async with asyncio.timeout(8):
                await self.release.wait()
            if self.protocol_fault:
                raise MCPError(code=-32603, message="Report backend unavailable")
            if not 1 <= size <= 64:
                raise ValueError("Report exceeds retention limit")
            return "report ready" if size == 12 else "x" * size
        except asyncio.CancelledError:
            self.stopped.set()
            raise
        finally:
            self.finished.set()


class SynchronousClient(Client):
    """Disable the SDK's automatic Tasks opt-in for the capability-negative case."""
    _auto_internal_extensions = False


def connect(identity, port, factory=loopback_client, client=Client):
    url = f"http://127.0.0.1:{port}/mcp"
    transport = StreamableHttpTransport(url, auth=identity, httpx_client_factory=factory)
    return client(transport, mode="2026-07-28", timeout=5)


async def verify_revocation(resumed, policy, second_port, alice):
    async with loopback_client() as http:
        unsupported = await http.post(f"http://127.0.0.1:{second_port}/mcp",
                                      headers={"Authorization": f"Bearer {alice}", "Mcp-Method": "tasks/update"},
                                      json={"jsonrpc": "2.0", "id": "update", "method": "tasks/update", "params": {}})
        # A permitted routing header must not smuggle an unsupported method past the SDK.
        mismatch = await http.post(
            f"http://127.0.0.1:{second_port}/mcp",
            headers={"Authorization": f"Bearer {alice}", "Mcp-Method": "tasks/get",
                     "Mcp-Protocol-Version": "2026-07-28", "Accept": "application/json, text/event-stream"},
            json={"jsonrpc": "2.0", "id": "mismatch", "method": "tasks/update", "params": {
                "taskId": resumed.task_id, "_meta": {
                    "io.modelcontextprotocol/protocolVersion": "2026-07-28",
                    "io.modelcontextprotocol/clientInfo": {"name": "probe", "version": "1"},
                    "io.modelcontextprotocol/clientCapabilities": {"extensions": {TASKS_EXTENSION_ID: {}}}}}})
    assert unsupported.status_code == 403
    assert mismatch.status_code == 400 and mismatch.json()["error"]["code"] == -32020
    # Polls use the current binding, even when the result is already available.
    await checkpoint("revoke")
    await rejected(resumed.status, -32603)
    async with loopback_client() as http:
        denial = await http.post(f"http://127.0.0.1:{second_port}/mcp", headers={"Authorization": f"Bearer {alice}", "Mcp-Method": "tasks/get"},
                                 json={"jsonrpc": "2.0", "id": "revoked", "method": "tasks/get",
                                       "params": {"taskId": resumed.task_id}})
    assert denial.status_code == 403 and not denial.content
    await checkpoint("restore")
    assert (await resumed.status()).task_id == resumed.task_id
    policy.enabled = False
    try:
        await rejected(resumed.status, -32602)
        await rejected(resumed.cancel, -32602)
    finally:
        policy.enabled = True


async def verify_poll_limit(resumed, policy):
    # Freeze only the fixture rate clock; actual task execution and TTL use real time.
    tick = [time.monotonic() + 2]
    policy.clock = lambda: tick[0]
    for _ in range(16):
        assert (await resumed.status()).status == "completed"
    await rejected(resumed.status, -32000)
    tick[0] += 2
    assert (await resumed.status()).status == "completed"
    return tick


async def race_cancel_and_completion(reader, work, policy):
    # Do not finish before cancellation has reached the server.
    policy.cancel_entered.clear()
    work.hold_next()
    raced = await call_tool_task(reader, "report")
    await work.started.wait()

    async def finish():
        await policy.cancel_entered.wait()
        work.release.set()

    await asyncio.gather(raced.cancel(), finish())
    end = await raced.wait(timeout=5)
    assert end.task_id == raced.task_id and end.status in {"completed", "cancelled"}
    assert (await raced.status()).status == end.status
    assert work.calls == 3


async def verify_lost_receipt(reader, work, alice, second_port):
    # Discard a successfully dispatched submit response before the application sees a receipt.
    observed_response = asyncio.Event()

    async def lose_receipt(response):
        if response.request.headers.get("Mcp-Method") == "tools/call":
            assert response.status_code == 200
            await response.aclose()
            observed_response.set()
            raise httpx2.ReadError("lost task receipt", request=response.request)

    def lossy_client(**kwargs):
        return httpx2.AsyncClient(trust_env=False, event_hooks={"response": [lose_receipt]}, **kwargs)

    work.hold_next()
    try:
        async with connect(alice, second_port, lossy_client) as lossy:
            await call_tool_task(lossy, "report")
            raise AssertionError("client unexpectedly received the lost receipt")
    except (httpx2.ReadError, MCPError):
        assert observed_response.is_set()
    await work.started.wait()
    assert work.calls == 5
    for _ in range(7):
        await rejected(lambda: call_tool_task(reader, "report"), -32000, "Active task limit")
    await rejected(lambda: call_tool_task(reader, "report"), -32000, "Rate limit")
    work.release.set()
    await work.finished.wait()
    assert work.calls == 5


async def exercise():
    alice, bob, carol = (os.environ[f"TASKS_CLIENT_{key}"] for key in "ABC")
    remote = FastMCP("remote-reports", auth=StaticTokenVerifier({
        os.environ["TASKS_REMOTE_A"]: {"client_id": "tenant-a", "sub": "alice"},
        os.environ["TASKS_REMOTE_B"]: {"client_id": "tenant-b", "sub": "alice"},
        os.environ["TASKS_REMOTE_C"]: {"client_id": "tenant-a", "sub": "carol"},
    }))
    policy = ReportTasks()
    remote.add_extension(policy)
    work = ReportWork()
    remote.tool(task=TaskConfig(mode="required"))(work.report)

    async with run_server_async(remote) as url:
        print("PROBE upstream", urlsplit(url).port, flush=True)
        first_port, second_port = map(int, (await asyncio.to_thread(input)).split())

        try:
            async with connect(alice, first_port, client=SynchronousClient) as synchronous:
                await rejected(lambda: synchronous.session.call_tool("report", {}), -32021)
                assert work.calls == 0
            async with connect(alice, first_port) as submitter:
                discovery = await submitter.session.send_discover("2026-07-28")
                assert discovery["capabilities"]["extensions"][TASKS_EXTENSION_ID] == {}
                assert [tool.name for tool in await submitter.list_tools()] == ["report"]
                first = await call_tool_task(submitter, "report")
                assert submitter.protocol_version == "2026-07-28"
                receipt = first.create_result
                assert receipt.result_type == "task"
            await work.started.wait()
            print("PROBE submitted", flush=True)
            restart_port = int(await asyncio.to_thread(input))
            async with connect(alice, restart_port) as restarted:
                assert (await ToolTask(restarted, "report", receipt).status()).status == "working"
            await checkpoint("resumed")
            for identity in (bob, carol):
                async with connect(identity, second_port) as other:
                    foreign = ToolTask(other, "report", receipt)
                    for operation in (foreign.status, foreign.cancel):
                        await rejected(operation, -32602)

            async with connect(alice, second_port) as reader:
                resumed = ToolTask(reader, "report", receipt)
                assert (await resumed.status()).status == "working"
                await rejected(lambda: call_tool_task(reader, "report"), -32000)
                assert work.calls == 1
                work.release.set()
                assert (await resumed.result()).content[0].text == "report ready"
                assert (await resumed.status()).status == "completed"
                for identity in (bob, carol):
                    async with connect(identity, second_port) as other:
                        await rejected(ToolTask(other, "report", receipt).result, -32602)
                assert work.calls == 1
                work.hold_next()
                second = await call_tool_task(reader, "report")
                assert second.task_id != resumed.task_id
                await work.started.wait()
                await second.cancel()
                assert (await second.wait(timeout=5)).status == "cancelled"
                await asyncio.wait_for(work.stopped.wait(), timeout=5)
                assert work.calls == 2
                await verify_revocation(resumed, policy, second_port, alice)
                tick = await verify_poll_limit(resumed, policy)
                await race_cancel_and_completion(reader, work, policy)
                invalid = await call_tool_task(reader, "report", {"size": 65})
                failure = await invalid.wait(timeout=5)
                assert failure.status == "completed" and failure.task_id == invalid.task_id
                assert failure.result["isError"] is True
                assert work.calls == 4
                tick[0] += 2

                await verify_lost_receipt(reader, work, alice, second_port)
                assert receipt.ttl_ms == 5000
                await asyncio.sleep(receipt.ttl_ms / 1000)
                try:
                    await resumed.status()
                except MCPError as error:
                    assert error.error.code == -32602
                else:
                    raise AssertionError("remote retained the completed task after its advertised TTL")
                tick[0] += 2
                after_expiry = await call_tool_task(reader, "report", {"size": 64})
                assert (await after_expiry.result()).content[0].text == "x" * 64
                assert work.calls == 6
                work.protocol_fault = True
                failed = await call_tool_task(reader, "report")
                terminal = await failed.wait(timeout=5)
                assert terminal.task_id == failed.task_id and terminal.status == "failed"
                assert terminal.error["code"] == -32603 and terminal.result is None
                assert work.calls == 7
                accepted = [event for event in policy.events if event[-1] == "accepted"]
                assert len(accepted) == len({event[2] for event in accepted}) == work.calls
                for handle, expected in ((first, {"working", "completed"}),
                                         (second, {"cancel-requested", "cancelled"}),
                                         (invalid, {"tool-error"}), (failed, {"failed"})):
                    events = [event for event in policy.events if event[1] == handle.task_id]
                    assert len({event[2] for event in events}) == 1
                    assert expected <= {event[-1] for event in events}
        finally:
            work.release.set()


async def main():
    async with asyncio.timeout(35):
        await exercise()
    print("PROBE passed: disconnected submitter; owner reconnect; foreign lookup/cancel denied; bounded admission and polling; lost receipt; race; revocation; backend cancellation and expiry observed", flush=True)


if __name__ == "__main__":
    asyncio.run(main())
