#!/usr/bin/env python3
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

"""Send ShenYu HTTP v1 registration events using the Python standard library."""

import argparse
import http.client
import ipaddress
import json
import os
import sys
import threading
from urllib.parse import urlsplit

METADATA_PATH = "/shenyu-client/register-metadata"
URI_PATH = "/shenyu-client/register-uri"
OFFLINE_PATH = "/shenyu-client/offline"
VERSION_HEADER = "X-Shenyu-Register-Protocol-Version"
MAX_REPLY_BYTES = 64 * 1024
TIMEOUT_SECONDS = 5


class RegistrationError(Exception):
    """A bounded diagnostic, safe to display without an HTTP body or credentials."""

    def __init__(self, status, code):
        self.status = status
        self.code = code
        super().__init__(f"{code} (HTTP {status})" if status else code)


def loopback(host):
    if host == "localhost":
        return True
    try:
        return ipaddress.ip_address(host).is_loopback
    except ValueError:
        return False


class JsonEndpoint:
    def __init__(self, base_url):
        self.target = urlsplit(base_url)
        host = self.target.hostname
        if (not host or self.target.username is not None or self.target.password is not None
                or self.target.query or self.target.fragment):
            raise ValueError("expected an HTTP(S) URL without embedded credentials, query or fragment")
        if self.target.scheme != "https" and not (self.target.scheme == "http" and loopback(host)):
            raise ValueError("use HTTPS outside loopback")

    def send(self, path, payload, headers):
        connection_type = (http.client.HTTPSConnection if self.target.scheme == "https"
                           else http.client.HTTPConnection)
        conn = connection_type(self.target.hostname, self.target.port, timeout=TIMEOUT_SECONDS)
        try:
            conn.request("POST", self.target.path.rstrip("/") + path,
                         body=json.dumps(payload).encode("utf-8"),
                         headers={"Content-Type": "application/json", **headers})
            response = conn.getresponse()
            body = response.read(MAX_REPLY_BYTES + 1)
            if len(body) > MAX_REPLY_BYTES:
                raise RegistrationError(response.status, "RESPONSE_TOO_LARGE")
            return response.status, body
        except (OSError, http.client.HTTPException) as exc:
            # A broken connection does not establish whether Admin queued the event.
            raise RegistrationError(0, "DELIVERY_UNKNOWN") from exc
        finally:
            conn.close()


def acknowledgement(status, body):
    if status != 200 or body.strip() != b"success":
        raise RegistrationError(status, "REGISTRATION_REJECTED")
    return "success"


class AdminTransport:
    """Used only on the trusted side of the registration-only listener."""

    def __init__(self, base_url, username, password):
        self.endpoint = JsonEndpoint(base_url)
        self.username = username
        self.password = password
        self.token = None
        self.lock = threading.Lock()

    def _login(self):
        status, body = self.endpoint.send("/platform/login",
                                          {"userName": self.username, "password": self.password}, {})
        try:
            result = json.loads(body)
            token = result["data"]["token"] if result["code"] == 200 else None
        except (ValueError, KeyError, TypeError):
            token = None
        if status != 200 or not isinstance(token, str) or not token:
            raise RegistrationError(status, "ADMIN_LOGIN_REJECTED")
        return token

    def _access_token(self, rejected=None):
        with self.lock:
            if self.token is None or self.token == rejected:
                self.token = self._login()
            return self.token

    def post(self, path, payload, version="1"):
        if path not in (METADATA_PATH, URI_PATH, OFFLINE_PATH):
            raise ValueError("unsupported registration resource")
        headers = {} if version is None else {VERSION_HEADER: version}
        token = self._access_token()
        headers["X-Access-Token"] = token
        status, body = self.endpoint.send(path, payload, headers)
        if status == 401:
            # Shiro rejected authentication before the controller received the event.
            headers["X-Access-Token"] = self._access_token(rejected=token)
            status, body = self.endpoint.send(path, payload, headers)
        return acknowledgement(status, body)


class RegistrationClient:
    """Send one business service's events to its operator-provisioned endpoint."""

    def __init__(self, url, token):
        self.endpoint = JsonEndpoint(url)
        if not token:
            raise ValueError("missing registration credential")
        self.headers = {"Authorization": "Bearer " + token, VERSION_HEADER: "1"}

    def post(self, path, payload):
        return acknowledgement(*self.endpoint.send(path, payload, self.headers))

    def publish(self, action, target, route=None):
        uri = {**target, "rpcType": "http", "protocol": "http://"}
        if action == "register":
            self.post(METADATA_PATH, {**target, "rpcType": "http", "path": route,
                                      "ruleName": route, "enabled": True,
                                      "registerMetaData": True, "pluginNames": ["divide"]})
            return self.post(URI_PATH, {**uri, "eventType": "REGISTER"})
        if action == "heartbeat":
            return self.post(URI_PATH, {**uri, "eventType": "HEARTBEAT"})
        if action == "offline":
            return self.post(OFFLINE_PATH, {**uri, "eventType": "OFFLINE"})
        raise ValueError("unsupported registration operation")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("register", "heartbeat", "offline"))
    parser.add_argument("--url", required=True, help="registration-only listener URL")
    parser.add_argument("--service", required=True)
    parser.add_argument("--namespace", required=True)
    parser.add_argument("--context", required=True, help="service context path")
    parser.add_argument("--path", help="public API path (required for register)")
    parser.add_argument("--host", required=True, help="bound service host")
    parser.add_argument("--port", type=int, required=True, help="bound service port")
    args = parser.parse_args()
    if args.action == "register" and not args.path:
        parser.error("--path is required for register")
    target = {"appName": args.service, "namespaceId": args.namespace, "contextPath": args.context,
              "host": args.host, "port": args.port}
    try:
        client = RegistrationClient(args.url, os.environ.get("SHENYU_REGISTRATION_TOKEN"))
        print(client.publish(args.action, target, args.path))
    except (RegistrationError, ValueError) as exc:
        print(str(exc), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
