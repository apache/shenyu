#!/usr/bin/env python3
# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements. See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License. You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Run a disposable H2 Admin, WebSocket sync, HTTP gateway and four loopback services."""

import argparse
import json
import os
import secrets
import socket
import subprocess
import tempfile
import threading
import time
from contextlib import ExitStack, contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode
from urllib.request import Request, urlopen

NAMESPACE = "649330b6-c2d7-4edc-be8e-8a54df9eb385"
HOST = "127.0.0.1"
HERE = Path(__file__).resolve().parent


def free_port():
    with socket.socket() as sock:
        sock.bind((HOST, 0))
        return sock.getsockname()[1]


def request(url, method="GET", data=None, headers=None):
    headers = dict(headers or {})
    if data is not None:
        headers["Content-Type"] = "application/json"
    body = None if data is None else json.dumps(data).encode()
    try:
        with urlopen(Request(url, body, headers, method=method), timeout=3) as response:
            return response.status, response.read().decode()
    except HTTPError as error:
        with error:
            return error.code, error.read().decode()


def eventually(check, description, timeout=30):
    deadline = time.monotonic() + timeout
    while True:
        try:
            value = check()
            if value:
                return value
        except (URLError, ConnectionError, TimeoutError, socket.timeout):
            pass
        if time.monotonic() >= deadline:
            raise RuntimeError("Timed out waiting for " + description)
        time.sleep(0.15)


@contextmanager
def backend(marker):
    hits = []

    class Handler(BaseHTTPRequestHandler):
        def do_GET(self):
            hits.append(self.path)
            body = marker.encode()
            self.send_response(200)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def log_message(self, *_):
            pass

    with ThreadingHTTPServer((HOST, 0), Handler) as server:
        worker = threading.Thread(target=server.serve_forever, daemon=True)
        worker.start()
        try:
            yield server.server_port, hits
        finally:
            server.shutdown()
            worker.join()


@contextmanager
def launch(command, directory, env, log):
    with log.open("w") as output:
        process = subprocess.Popen(command, cwd=directory, env=env, stdout=output, stderr=subprocess.STDOUT)
        try:
            yield process
        finally:
            process.terminate()
            try:
                process.wait(15)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()


class Admin:
    def __init__(self, port):
        self.url = f"http://{HOST}:{port}"
        self.headers = {}

    def call(self, method, path, data=None):
        status, raw = request(self.url + path, method, data, self.headers)
        if status == 200 and raw == "success":
            return raw
        result = json.loads(raw)
        if status != 200 or result.get("code") != 200:
            raise RuntimeError(f"Admin {method} {path} returned {status}: {result.get('message')}")
        return result.get("data")

    def rows(self, resource, **params):
        query = urlencode(dict(currentPage=1, pageSize=100, namespaceId=NAMESPACE, **params))
        return self.call("GET", f"/{resource}?{query}")["dataList"]

    def register(self, service, port, plugin_id):
        prefix = "/" + service
        dto = dict(appName=service, contextPath=prefix, rpcType="http", namespaceId=NAMESPACE, host=HOST, port=port)
        self.call("POST", "/shenyu-client/register-metadata",
                  dict(dto, path=prefix + "/**", ruleName=service, enabled=True, registerMetaData=False, pluginNames=[]))
        selector = eventually(lambda: self.rows("selector", name=prefix, pluginId=plugin_id), prefix)[0]
        self.call("POST", "/shenyu-client/register-uri", dict(dto, protocol="http://", eventType="REGISTER"))
        def registered():
            detail = self.call("GET", "/selector/" + selector["id"])
            return detail if detail.get("discoveryUpstreams") else None
        return eventually(registered, "registered upstreams for " + service)


def update_pool(admin, selector, nodes):
    # PUT replaces the complete set for this example's dedicated LOCAL discovery handler.
    handler = selector["discoveryHandler"]["id"]
    entries = []
    for port, label, state in nodes:
        props = dict(healthCheckEnabled=state == "down", notReady=state == "not-ready")
        if label is not None:
            props["labels"] = {"dev": label}
        entries.append(dict(discoveryHandlerId=handler, namespaceId=NAMESPACE, protocol="http://",
                            url=f"{HOST}:{port}", status=1 if state == "down" else 0, weight=100, props=json.dumps(props)))
    admin.call("PUT", "/discovery-upstream/" + handler, entries)


def exercise(admin, base, tokens, backends, alice_process, gateway_log):
    divide = admin.rows("namespace-plugin", name="divide")[0]
    users = admin.register("user-service", backends["shared"][0], divide["pluginId"])
    admin.register("order-service", backends["orders"][0], divide["pluginId"])
    alice, bob, shared = (backends[key][0] for key in ("alice", "bob", "shared"))
    baseline = [(alice, "red", "ready"), (bob, "blue", "ready"), (shared, "shared", "ready")]
    service, original = users["id"], json.loads(divide["config"] or "{}")

    def policy(fallback):
        config = dict(original)
        if fallback:
            config["developerProfiles"] = {
                "selectors": {service: {"labelKey": "dev", "sharedValue": "shared", "fallback": fallback}},
                "principals": {name + "@example.test": {"labelValue": label, "selectors": [service]}
                               for name, label in (("alice", "red"), ("bob", "blue"))}}
        payload = {key: divide[key] for key in ("pluginId", "name", "sort", "enabled", "namespaceId")}
        admin.call("PUT", "/namespace-plugin/" + divide["id"], dict(payload, config=json.dumps(config)))

    def route(account=None, service_name="user-service", extra=None):
        headers = {"Authorization": "Bearer " + tokens[account]} if account else {}
        return request(base + "/" + service_name + "/who", headers=dict(headers, **(extra or {})))

    def expect(account, marker, **options):
        actual = route(account, **options)
        assert actual == (200, marker), (account, marker, actual)

    def wait_for(account, marker):
        def matches():
            status, body = route(account)
            return status == 503 if marker is None else (status, body) == (200, marker)
        eventually(matches, f"{account} -> {marker or '503'}")

    # Opt in while the service contains only its shared target; then publish personal targets.
    update_pool(admin, users, [(shared, "shared", "ready")])
    policy("strict")
    wait_for("alice", None)
    update_pool(admin, users, baseline)
    wait_for("alice", "alice")
    for name in ("alice", "bob", "alice", "bob"):
        expect(name, name)
        expect(name, "orders", service_name="order-service")
    assert gateway_log.read_text().count("Example matched cached selector and rule for " + service) >= 3, "Expected warm A/B selector and rule hits"
    expect(None, "shared", extra={"X-Developer": "alice"})
    expect("guest", "shared")
    assert request(base + "/user-service/who", headers={"Authorization": "Bearer unknown"})[0] == 401
    print("PASS  A/B at one cached URI, anonymous/unknown principal, unrelated service")

    before = len(backends["bob"][1])
    update_pool(admin, users, [(alice, "red", "not-ready"), *baseline[1:]])
    wait_for("alice", None)
    policy("shared")
    wait_for("alice", "shared")
    update_pool(admin, users, baseline)
    wait_for("alice", "alice")
    update_pool(admin, users, [(alice, "reassigned", "ready"), *baseline[1:]])
    wait_for("alice", "shared")
    update_pool(admin, users, baseline)
    wait_for("alice", "alice")
    alice_process.close()
    update_pool(admin, users, [(alice, "red", "down"), *baseline[1:]])
    wait_for("alice", "shared")
    policy("strict")
    wait_for("alice", None)
    update_pool(admin, users, baseline[1:])
    policy("shared")
    wait_for("alice", "shared")
    with backend("alice-restarted") as (restarted, hits):
        update_pool(admin, users, [(restarted, "red", "ready"), *baseline[1:]])
        wait_for("alice", "alice-restarted")
        assert hits, "The restarted instance did not receive a request"
        update_pool(admin, users, baseline[1:])
        wait_for("alice", "shared")
    assert len(backends["bob"][1]) == before, "Bob received an Alice request"
    print("PASS  strict/shared on not-ready, unhealthy and removed instances, relabel, restart and recipient counts")

    # Drain personal instances before rollback; an unlabelled member is selectable again after disable.
    update_pool(admin, users, [(shared, None, "ready")])
    wait_for("alice", None)
    policy(None)
    wait_for("alice", "shared")
    expect("bob", "shared")
    print("PASS  rollback to ordinary unlabelled routing")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--admin", type=Path, required=True, help="extracted Admin distribution")
    parser.add_argument("--gateway", type=Path, required=True, help="extracted minimal HTTP distribution")
    parser.add_argument("--client", choices=("netty", "webClient"), default="netty")
    parser.add_argument("--output", type=Path, required=True, help="new directory for process logs")
    args = parser.parse_args()
    admin_dir, gateway_dir, output = (p.resolve() for p in (args.admin, args.gateway, args.output))
    output.mkdir(parents=True, exist_ok=False)
    java_bin = Path(os.environ["JAVA_HOME"]) / "bin"
    tokens = {name: secrets.token_urlsafe(32) for name in ("alice", "bob", "guest")}
    env = dict(os.environ, SHENYU_SYNC_WEBSOCKET_TOKEN=secrets.token_urlsafe(32),
               SHENYU_JWT_SECRET_KEY=secrets.token_urlsafe(48))
    admin_port, gateway_port = free_port(), free_port()
    java = [str(java_bin / "java"), "-Xmx768m", "-XX:ActiveProcessorCount=2",
            f"-Dlogging.config={gateway_dir / 'conf/logback.xml'}"]
    bind = ["--server.address=" + HOST, "--spring.jmx.enabled=false"]
    with ExitStack() as stack:
        temp = Path(stack.enter_context(tempfile.TemporaryDirectory()))
        admin_command = [*java, "-cp", os.pathsep.join(map(str, (admin_dir / "conf", admin_dir / "lib/*"))),
                         "org.apache.shenyu.admin.ShenyuAdminBootstrap", *bind, f"--server.port={admin_port}",
                         "--spring.profiles.active=h2", "--spring.datasource.url=jdbc:h2:mem:profiles;DB_CLOSE_DELAY=-1;MODE=MySQL",
                         "--shenyu.sync.websocket.allowOrigins=ws://127.0.0.1", "--shenyu.register.props.checked=false"]
        stack.enter_context(launch(admin_command, temp, env, output / "admin.log"))
        admin = Admin(admin_port)
        login = eventually(lambda: admin.call("POST", "/platform/login", {"userName": "admin", "password": "123456"}),
                           "H2 Admin login", timeout=90)
        admin.headers = {"X-Access-Token": login["token"]}

        subprocess.run([str(java_bin / "javac"), "-proc:none", "-cp", str(gateway_dir / "lib/*"),
                        "-d", str(temp), str(HERE / "ExampleIdentity.java")], check=True)
        gateway_command = [*java, "-cp", os.pathsep.join(map(str, (temp, gateway_dir / "lib/*"))),
                           "org.apache.shenyu.bootstrap.http.ShenyuHttpApplication", *bind, f"--server.port={gateway_port}",
                           "--spring.main.sources=org.apache.shenyu.examples.divide.ExampleIdentity",
                           f"--spring.config.location=file:{gateway_dir / 'conf/application.yml'}",
                           f"--shenyu.httpclient.strategy={args.client}",
                           f"--shenyu.sync.websocket.urls=ws://{HOST}:{admin_port}/websocket",
                           "--shenyu.sync.websocket.allow-origin=ws://127.0.0.1",
                           "--logging.level.org.apache.shenyu.plugin.divide.DivideProfileRoutes=DEBUG",
                           "--shenyu.selector-match-cache.cache.enabled=true", "--shenyu.rule-match-cache.cache.enabled=true"]
        gateway_env = dict(env, **{"EXAMPLE_TOKEN_" + name.upper(): token for name, token in tokens.items()})
        stack.enter_context(launch(gateway_command, temp, gateway_env, output / "gateway.log"))
        base = f"http://{HOST}:{gateway_port}"
        eventually(lambda: request(base + "/actuator/health/readiness")[0] == 200, "gateway WebSocket sync", timeout=90)
        alice_process = stack.enter_context(ExitStack())
        backends = {name: stack.enter_context(backend(name)) for name in ("bob", "shared", "orders")}
        backends["alice"] = alice_process.enter_context(backend("alice"))
        exercise(admin, base, tokens, backends, alice_process, output / "gateway.log")
        decisions = (output / "gateway.log").read_text()
        for reason in ("personal_match", "shared_selection", "strict_miss", "shared_fallback", "shared_miss"):
            assert "reason=" + reason in decisions, "Missing gateway decision " + reason
        print("PASS  gateway reported personal, shared, fallback and miss reasons")


if __name__ == "__main__":
    main()
