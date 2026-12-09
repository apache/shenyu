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

"""Rank an already eligible HTTP target partition using a verified EndpointSlice snapshot."""

import argparse
import http.client
import ipaddress
import json
import os
import sys
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

MAX_ENDPOINTS = 64
MAX_AGE = 15
BACKEND_PORT = 8080
HOLD_SECONDS = 25


def owned_slice(item, source):
    meta = item["metadata"]
    labels = meta.get("labels", {})
    owners = meta.get("ownerReferences", [])
    return (
        item.get("apiVersion") == "discovery.k8s.io/v1"
        and item.get("kind") == "EndpointSlice"
        and meta.get("namespace") == source["namespace"]
        and labels.get("kubernetes.io/service-name") == source["service"]
        and labels.get("endpointslice.kubernetes.io/managed-by") == source["manager"]
        and any(
            owner.get("apiVersion") == "v1"
            and owner.get("kind") == "Service"
            and owner.get("name") == source["service"]
            and owner.get("uid") == source["serviceUid"]
            for owner in owners
        )
    )


def endpoint_facts(snapshot, source):
    zones, unready, draining = {}, set(), set()
    count = 0
    if len(snapshot["items"]) > 16:
        raise ValueError("prototype slice bound exceeded")
    for item in snapshot["items"]:
        if not owned_slice(item, source):
            continue
        if not any(
            p.get("name") == "http" and p.get("protocol", "TCP") == "TCP" and p.get("port") == BACKEND_PORT
            for p in item.get("ports") or []
        ):
            continue
        for endpoint in item.get("endpoints") or []:
            conditions = endpoint.get("conditions", {})
            for raw in endpoint["addresses"]:
                count += 1
                if count > MAX_ENDPOINTS:
                    raise ValueError("prototype discovery bound exceeded")
                ip = ipaddress.ip_address(raw)
                if item.get("addressType") != "IPv" + str(ip.version):
                    continue
                host = "[" + str(ip) + "]" if ip.version == 6 else str(ip)
                address = f"{host}:{BACKEND_PORT}"
                if conditions.get("ready") is False or conditions.get("serving") is False:
                    unready.add(address)
                if conditions.get("terminating") is True:
                    draining.add(address)
                zone = endpoint.get("zone")
                # Conflicting duplicates during slice churn remove locality preference.
                if address not in zones:
                    zones[address] = zone
                elif zones[address] != zone:
                    zones[address] = None
    return zones, unready, draining


class Backend(BaseHTTPRequestHandler):
    """One HTTP work slot per private fixture backend; control probes never take the slot."""

    def do_GET(self):
        if self.path == "/capacity":
            self.respond(200, "busy" if self.server.slot.locked() else "ready")
        elif self.path == "/release":
            self.server.release.set()
            self.respond(200, "released")
        elif self.path not in ("/health", "/hold"):
            self.respond(404, "unknown")
        elif not self.server.slot.acquire(blocking=False):
            self.respond(503, "busy")
        else:
            try:
                if self.path == "/hold":
                    self.server.release.clear()
                    self.server.release.wait(HOLD_SECONDS)
                self.respond(200, os.environ["HOSTNAME"])
            finally:
                self.server.slot.release()

    def respond(self, status, value):
        self.send_response(status)
        self.end_headers()
        self.wfile.write(value.encode())

    def log_message(self, fmt, *args):
        pass


def call_backend(target, operation):
    if target.startswith("["):
        host, _, port = target[1:].partition("]:")
    else:
        host, _, port = target.rpartition(":")
    ipaddress.ip_address(host)
    if int(port) != BACKEND_PORT:
        raise ValueError("unexpected fixture port")
    timeout = HOLD_SECONDS + 3 if operation == "hold" else 3
    connection = http.client.HTTPConnection(host, BACKEND_PORT, timeout=timeout)
    try:
        connection.request("GET", "/" + operation)
        response = connection.getresponse()
        if response.status != 200:
            raise RuntimeError(f"fixture backend returned HTTP {response.status}")
        return response.read(100).decode()
    finally:
        connection.close()


def query_backends(action, addresses):
    if len(addresses) > MAX_ENDPOINTS:
        raise ValueError("prototype partition bound exceeded")
    if action == "dispatch":
        result = {"candidates": addresses}
        if addresses:
            result["backend"] = call_backend(addresses[0], "health")
        return result
    return {address: call_backend(address, action) for address in addresses}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["backend", "dispatch", "capacity", "hold", "release"])
    action = parser.parse_args().action
    if action == "backend":
        with ThreadingHTTPServer(("0.0.0.0", BACKEND_PORT), Backend) as server:
            server.slot = threading.Lock()
            server.release = threading.Event()
            server.serve_forever()
    else:
        payload = sys.stdin.buffer.read(65537)
        if len(payload) > 65536:
            raise ValueError("selection payload too large")
        print(json.dumps(query_backends(action, json.loads(payload))))
