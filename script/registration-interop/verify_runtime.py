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

"""HTTP observations shared by the two local registration verifiers."""

import argparse
import json
import os
import time
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode, urlsplit
from urllib.request import ProxyHandler, Request, build_opener


def fetch(url, *, body=None, token=None):
    headers = {"Content-Type": "application/json"}
    if token:
        headers["X-Access-Token"] = token
    data = None if body is None else json.dumps(body).encode()
    request = Request(url, data=data, headers=headers)
    try:
        response = build_opener(ProxyHandler({})).open(request, timeout=5)
    except HTTPError as error:
        response = error
    with response:
        return response.status, json.load(response)


def await_value(label, probe, producer=None):
    deadline = time.monotonic() + 100
    while time.monotonic() < deadline:
        if producer and producer.poll() is not None:
            raise RuntimeError(f"Java producer exited {producer.returncode} before {label}")
        try:
            value = probe()
            if value:
                return value
        except (URLError, TimeoutError, ConnectionError, json.JSONDecodeError):
            pass
        time.sleep(0.5)
    raise TimeoutError(label)


def local_url(value):
    parsed = urlsplit(value)
    if parsed.scheme != "http" or parsed.hostname not in {"localhost", "127.0.0.1", "::1"} or parsed.username:
        raise argparse.ArgumentTypeError("Use a disposable HTTP service on loopback")
    return value.rstrip("/")


class Observer:
    """Operator-side verification of the persisted registration and gateway response."""

    def __init__(self, admin, namespace):
        self.admin = admin
        self.namespace = namespace
        username = os.environ["SHENYU_REGISTRATION_USERNAME"]
        password = os.environ["SHENYU_REGISTRATION_PASSWORD"]
        status, login = fetch(admin + "/platform/login", body={"userName": username, "password": password})
        if status != 200 or login.get("code") != 200:
            raise RuntimeError(f"Admin test account could not log in (HTTP {status})")
        self.token = login["data"]["token"]

    def data(self, path, **query):
        status, value = fetch(self.admin + path + "?" + urlencode(query), token=self.token)
        if status != 200 or value.get("code") != 200:
            raise RuntimeError(f"Admin observation failed for {path} (HTTP {status})")
        return value["data"]

    def page(self, path, **query):
        return self.data(path, currentPage=1, pageSize=100, namespaceId=self.namespace, **query)["dataList"]

    def selectors(self, context):
        return [row for row in self.page("/selector", pluginId="5", name=context) if row["name"] == context]

    def upstreams(self, selector_id):
        return self.data("/selector/" + selector_id).get("discoveryUpstreams")

    def heartbeat(self, port):
        return next((row.get("lastHeartBeatTime") for row in self.page("/instance", instancePort=port)
                     if str(row.get("instancePort")) == str(port) and row.get("lastHeartBeatTime")), None)


def unavailable_route(url):
    status, body = fetch(url)
    if status == 200 and isinstance(body, dict) and body.get("code") == -119:
        return {"status": status, "body": body}
