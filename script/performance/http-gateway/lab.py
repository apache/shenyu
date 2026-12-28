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

"""Disposable Docker fixture for the HTTP synchronization and shadow benchmarks."""
import http.client
import json
import os
import secrets
import subprocess
import time
from pathlib import Path
from urllib.parse import urlencode

HERE = Path(__file__).resolve().parent
NAMESPACES = ("649330b6-c2d7-4edc-be8e-8a54df9eb385", "78390000-0000-4000-8000-000000000002")


def request(port, path, method="GET", data=None, token=None):
    connection = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    headers = {"Content-Type": "application/json"}
    if token:
        headers["X-Access-Token"] = token
    try:
        connection.request(method, path, json.dumps(data) if data is not None else None, headers)
        response = connection.getresponse()
        return response.status, response.read().decode(), response.getheader("X-Route")
    finally:
        connection.close()


def wait_for(check, seconds=60):
    end = time.monotonic() + seconds
    while time.monotonic() < end:
        try:
            result = check()
            if result:
                return result
        except (OSError, http.client.HTTPException):
            pass
        time.sleep(0.2)
    raise TimeoutError(f"Readiness check failed after {seconds}s: {check}")


def condition(path):
    return {"paramType": "uri", "operator": "match", "paramName": "/", "paramValue": path}


class Lab:
    def __init__(self, output, mode, window=0):
        self.output = output
        self.project = "shenyu-bench-" + secrets.token_hex(6)
        self.env = dict(os.environ, WINDOW_MS=str(window), LAB_PASSWORD=secrets.token_hex(32), SHADOW_MODE=mode)
        self.token = None
        self.mode = mode

    def compose(self, *args, stdin=None, timeout=120):
        result = subprocess.run(["docker", "compose", "-p", self.project, "-f", str(HERE / "compose.yml"), *args],
                                env=self.env, text=True, input=stdin, stdout=subprocess.PIPE,
                                timeout=timeout, check=True)
        return result.stdout.strip()

    def sql(self, statement, *variables, user="postgres"):
        return self.compose("exec", "-T", "db", "psql", "-qAt", "-v", "ON_ERROR_STOP=1",
                            "-U", user, "-d", "shenyu", *variables, stdin=statement)

    def port(self, service, port):
        return int(self.compose("port", service, str(port)).rsplit(":", 1)[1])

    def api(self, method, path, data=None):
        status, body, _ = request(self.admin, path, method, data, self.token)
        if status == 200 and body == "success":
            return body
        value = json.loads(body)
        if status != 200 or value.get("code") != 200:
            raise RuntimeError(f"{method} {path}: {status}, {value.get('message')}")
        return value.get("data")

    def login(self):
        result = self.api("POST", "/platform/login", {"userName": "admin", "password": "123456"})
        return result["token"]

    def rows(self, resource, namespace, **params):
        query = urlencode(dict(currentPage=1, pageSize=100, namespaceId=namespace, **params))
        return self.api("GET", f"/{resource}?{query}")["dataList"]

    def register(self, namespace, app="http-benchmark", context="/bench", rule_name="live"):
        plugins = self.api("GET", "/namespace-plugin/all/" + namespace)
        divide = next(p["id"] for p in plugins if p["name"] == "divide")
        reg = dict(appName=app, contextPath=context, rpcType="http",
                   namespaceId=namespace, host="backend", port=8080)
        self.api("POST", "/shenyu-client/register-metadata",
                 dict(reg, path=context + "/**", ruleName=rule_name, enabled=True, registerMetaData=False,
                      pluginNames=[]))
        selectors = wait_for(lambda: [s for s in self.rows("selector", namespace, name=context, pluginId=divide)
                                      if s["name"] == context])
        selector, = selectors
        self.api("POST", "/shenyu-client/register-uri", dict(reg, protocol="http://", eventType="REGISTER"))
        rule, = wait_for(lambda: self.rows("rule", namespace, selectorId=selector["id"]))
        return self.api("GET", "/rule/" + rule["id"])

    def initialize(self, schema):
        self.compose("up", "-d", "--pull", "never", "--wait", "db", "backend", "candidate")
        self.sql("CREATE EXTENSION pg_stat_statements; CREATE ROLE bench LOGIN PASSWORD :'pw'; "
                 "GRANT ALL ON SCHEMA public TO bench;", "-v", "pw=" + self.env["LAB_PASSWORD"])
        self.sql(schema.read_text(), user="bench")
        if self.mode != "sync":
            port = 8081 if self.mode == "unavailable" else 8080
            handle = dict(enabled=self.mode != "off", target=f"http://candidate:{port}", methods=["GET"],
                          sampleRate=1.0, maxConcurrent=32, queueCapacity=64, timeoutMillis=200)
            self.sql((HERE / "shadow.sql").read_text(), "-v", "ns=" + NAMESPACES[0],
                     "-v", "handle=" + json.dumps(handle), user="bench")
        self.compose("up", "-d", "--pull", "never", "admin")
        self.admin = self.port("admin", 9095)
        self.token = wait_for(self.login)

    def gateways(self):
        services = ["gateway", "second"] if self.mode == "sync" else ["gateway"]
        self.compose("up", "-d", "--pull", "never", *services)
        return [self.port(service, 9195) for service in services]

    def __enter__(self):
        self.output.mkdir(parents=True, exist_ok=False)
        return self

    def __exit__(self, exc_type, exc, traceback):
        try:
            if exc_type:
                logs = self.compose("logs", "--no-color", "--tail", "200")
                (self.output / "failure.log").write_text(logs.replace(self.env["LAB_PASSWORD"], "[redacted]"))
        finally:
            self.compose("down", "--volumes", "--timeout", "3")
