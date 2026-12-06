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

"""Exercise the Python registration CLI on a disposable local Admin and gateway."""

import argparse
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import secrets
import subprocess
import sys
import tempfile
from threading import Thread
import time

from verify_runtime import Observer, await_value, fetch, local_url, unavailable_route


EXAMPLE = Path(__file__).resolve().parents[2] / "shenyu-examples/registration-http"


@contextmanager
def start_relay(settings, bearer):
    relay = subprocess.Popen([sys.executable, "-B", str(EXAMPLE / "scoped_relay.py"), "--config", str(settings)],
                             stdout=subprocess.PIPE, text=True, env={**os.environ, "SHENYU_REGISTRATION_TOKEN": bearer})
    try:
        address = relay.stdout.readline().split()
        if len(address) != 2 or address[0] != "LISTEN":
            raise RuntimeError("Scoped registration listener did not start")
        yield "http://127.0.0.1:" + address[1]
    finally:
        if relay.poll() is None:
            relay.terminate()
            try:
                relay.wait(timeout=5)
            except subprocess.TimeoutExpired:
                relay.kill()
                relay.wait()
        relay.stdout.close()


def verify(args):
    observer = Observer(args.admin, args.namespace)
    service = "reg-python-" + secrets.token_hex(5)
    context = "/" + service
    path = context + "/hello"
    payload = {"service": service, "result": "hello from Python"}
    business_url = args.gateway + path

    class Handler(BaseHTTPRequestHandler):
        def do_GET(self):
            if self.path not in ("/hello", path):
                self.send_error(404)
                return
            body = json.dumps(payload).encode()
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def log_message(self, *_):
            pass

    with ExitStack() as cleanup:
        backend = cleanup.enter_context(ThreadingHTTPServer(("127.0.0.1", 0), Handler))
        thread = Thread(target=backend.serve_forever, daemon=True)
        thread.start()
        cleanup.callback(thread.join)
        cleanup.callback(backend.shutdown)
        port = backend.server_port
        temp = Path(cleanup.enter_context(tempfile.TemporaryDirectory()))
        config = {"adminUrl": args.admin, "adminUsernameEnv": "SHENYU_REGISTRATION_USERNAME",
                  "adminPasswordEnv": "SHENYU_REGISTRATION_PASSWORD", "bindings": [
                      {"tokenEnv": "SHENYU_REGISTRATION_TOKEN", "expiresAt": int(time.time()) + 600,
                       "namespaceId": args.namespace, "appName": service, "contextPath": context,
                       "host": "127.0.0.1", "port": port, "paths": [path]}]}
        settings = temp / "relay.json"
        settings.write_text(json.dumps(config), encoding="utf-8")
        bearer = secrets.token_urlsafe(48)
        listeners = [cleanup.enter_context(start_relay(settings, bearer)) for _ in range(2)]

        def publish(action, url=listeners[0]):
            command = [sys.executable, "-B", str(EXAMPLE / "registration_client.py"), action, "--url",
                       url, "--namespace", args.namespace, "--service", service,
                       "--context", context, "--path", path, "--host", "127.0.0.1", "--port", str(port)]
            # The business process receives its own credential and never the operator's Admin login.
            response = subprocess.run(command, env={"SHENYU_REGISTRATION_TOKEN": bearer},
                                      check=True, capture_output=True, text=True, timeout=15)
            if response.stdout.strip() != "success":
                raise AssertionError(f"{action} was not acknowledged")

        def records():
            selectors = observer.selectors(context)
            if len(selectors) != 1:
                return None
            selector_id = selectors[0]["id"]
            rules = [row for row in observer.page("/rule", selectorId=selector_id) if row["name"] == path]
            upstreams = observer.upstreams(selector_id) or []
            if len(rules) == 1 and [row["url"] for row in upstreams] == [f"127.0.0.1:{port}"]:
                return {"selector": selector_id, "rule": rules[0]["id"], "upstream": upstreams[0]["url"]}

        publish("register")
        before = await_value("persisted registration", records)
        await_value("proxied Python response", lambda: fetch(business_url) == (200, payload))
        publish("register")
        # Separate relays let both requests reach Admin independently.
        with ThreadPoolExecutor(max_workers=2) as clients:
            list(clients.map(publish, ("register", "register"), listeners))
        publish("heartbeat")
        first = await_value("persisted heartbeat", lambda: observer.heartbeat(port))
        # Instance diagnostics and route admission are observed independently.
        time.sleep(1)
        publish("heartbeat")
        renewed = await_value("heartbeat renewal", lambda: last if (last := observer.heartbeat(port)) and last > first else None)
        after = await_value("idempotent registration", records)
        if after != before or fetch(business_url) != (200, payload):
            raise AssertionError("Repeated registration changed the persisted route or gateway result")
        publish("offline")
        await_value("offline upstream removal", lambda: observer.upstreams(before["selector"]) == [])
        offline = await_value("gateway convergence after offline", lambda: unavailable_route(business_url))
        if fetch(f"http://127.0.0.1:{port}/hello") != (200, payload):
            raise AssertionError("The backend must remain live while the gateway withdraws its route")
    return {"acknowledged_registrations": 4, "concurrent_retries": 2, "persisted_selectors_rules_upstreams": [1, 1, 1],
            "gateway_http_status": 200, "gateway_body": payload, "heartbeat_before": first, "heartbeat_after": renewed,
            "offline_upstreams": [], "gateway_after_offline": offline, "direct_backend_after_offline": 200}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--admin", type=local_url, required=True)
    parser.add_argument("--gateway", type=local_url, required=True)
    parser.add_argument("--namespace", required=True)
    print(json.dumps(verify(parser.parse_args()), ensure_ascii=False, sort_keys=True))
