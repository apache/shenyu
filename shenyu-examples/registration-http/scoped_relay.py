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

"""Reference endpoint for business processes with no direct access to Admin."""

import argparse
import hashlib
import ipaddress
import json
import os
import re
import socket
import ssl
import time
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path

from registration_client import (
    AdminTransport, METADATA_PATH, OFFLINE_PATH, RegistrationError, TIMEOUT_SECONDS,
    URI_PATH, VERSION_HEADER, loopback,
)


MAX_BODY = 32 * 1024
SEGMENT = re.compile(r"[A-Za-z0-9_-][A-Za-z0-9._-]*")
TOKEN = re.compile(r"[A-Za-z0-9._~+/=-]{32,512}")


class Rejected(Exception):
    def __init__(self, status, reason):
        super().__init__(reason)
        self.status = status


def unique_fields(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate JSON field")
        result[key] = value
    return result


def invalid_constant(_value):
    raise ValueError("non-finite JSON number")


def route_parts(path):
    if not isinstance(path, str) or len(path) > 255 or not path.startswith("/"):
        raise ValueError("expected a concrete absolute route")
    parts = path[1:].split("/")
    if not all(SEGMENT.fullmatch(part) for part in parts):
        raise ValueError("route contains an unsupported segment")
    return parts


class Binding:
    def __init__(self, values):
        self.identity = {name: values[name] for name in ("namespaceId", "appName", "contextPath", "host", "port")}
        self.identity["rpcType"] = "http"
        for field in ("namespaceId", "appName"):
            if not isinstance(values[field], str) or not SEGMENT.fullmatch(values[field]):
                raise ValueError("invalid service identity")
        host = values["host"]
        if not isinstance(host, str) or not host:
            raise ValueError("invalid configured upstream host")
        if not all(SEGMENT.fullmatch(part) for part in host.split(".")):
            try:
                ipaddress.ip_address(host)
            except ValueError:
                raise ValueError("invalid configured upstream host") from None
        if type(values["port"]) is not int or not 1 <= values["port"] <= 65535:
            raise ValueError("invalid configured upstream port")
        context = route_parts(values["contextPath"])
        paths = values["paths"]
        if not isinstance(paths, list) or not paths or any(route_parts(p)[:len(context)] != context for p in paths):
            raise ValueError("paths must belong to the bound context")
        self.paths = frozenset(paths)
        self.protocol = values.get("protocol", "http://")
        if self.protocol not in ("http://", "https://"):
            raise ValueError("invalid configured upstream protocol")
        self.expires = values["expiresAt"]
        if type(self.expires) is not int:
            raise ValueError("expiresAt must be Unix time in seconds")

    def message(self, operation, body):
        if not isinstance(body, dict):
            raise Rejected(400, "expected a JSON object")
        for key, value in self.identity.items():
            if type(body.get(key)) is not type(value) or body[key] != value:
                raise Rejected(403, "service identity is outside the binding")
        outgoing = self.identity.copy()
        if operation == METADATA_PATH:
            path = body.get("path")
            if not isinstance(path, str) or path not in self.paths:
                raise Rejected(403, "route is outside the binding")
            if body.get("pluginNames") not in (None, [], ["divide"]) or body.get("addPrefixed", False) is not False:
                raise Rejected(400, "unsupported Divide metadata")
            if body.get("enabled", True) is not True or body.get("registerMetaData", True) is not True:
                raise Rejected(400, "this profile registers enabled metadata")
            # Rule identity and policy are set by the binding, never by sender-supplied handles.
            outgoing.update(path=path, ruleName=path, serviceName=self.identity["appName"],
                            enabled=True, registerMetaData=True, addPrefixed=False, pluginNames=["divide"])
        else:
            if body.get("protocol", self.protocol) != self.protocol:
                raise Rejected(403, "upstream protocol is outside the binding")
            event = body.get("eventType")
            if operation == OFFLINE_PATH:
                allowed = ("OFFLINE",)
            elif operation == URI_PATH:
                if event is None:
                    event = "REGISTER"
                allowed = ("REGISTER", "HEARTBEAT")
            else:
                raise Rejected(404, "unknown registration operation")
            if event not in allowed:
                raise Rejected(400, "unsupported registration event")
            outgoing.update(eventType=event, protocol=self.protocol)
            if event == "HEARTBEAT":
                # This profile records liveness; arbitrary client diagnostics are not forwarded.
                outgoing["instanceInfo"] = "{}"
        return outgoing


class ScopedRelay:
    def __init__(self, config, admin):
        self.admin = admin
        self.bindings = {}
        contexts = {}
        addresses = {}
        for values in config["bindings"]:
            token = os.environ[values["tokenEnv"]]
            if not TOKEN.fullmatch(token):
                raise ValueError("expected a strong, URL-safe bearer secret of at least 32 characters")
            digest = hashlib.sha256(token.encode("ascii")).digest()
            if digest in self.bindings:
                raise ValueError("a bearer secret must identify one binding")
            binding = Binding(values)
            # One namespace/context creates one Divide selector, even across separate app names.
            namespace, context = values["namespaceId"], values["contextPath"]
            for existing, app in contexts.setdefault(namespace, {}).items():
                if context == existing and app == values["appName"]:
                    continue
                if context == existing or context.startswith(existing + "/") or existing.startswith(context + "/"):
                    raise ValueError("service contexts must not overlap within a namespace")
            contexts[namespace][context] = values["appName"]
            address = (namespace, values["host"], values["port"])
            if addresses.setdefault(address, context) != context:
                raise ValueError("distinct services must not share a diagnostic address")
            self.bindings[digest] = binding
        if not self.bindings:
            raise ValueError("at least one service binding is required")

    def authenticate(self, headers):
        auth = headers.get_all("Authorization", [])
        if len(auth) == 1:
            scheme, _, token = auth[0].partition(" ")
            if scheme.lower() == "bearer" and TOKEN.fullmatch(token):
                binding = self.bindings.get(hashlib.sha256(token.encode("ascii")).digest())
                if binding and binding.expires > time.time():
                    return binding
        raise Rejected(401, "invalid or expired service credential")


class RelayHandler(BaseHTTPRequestHandler):
    timeout = TIMEOUT_SECONDS

    def do_POST(self):
        try:
            if self.path not in (METADATA_PATH, URI_PATH, OFFLINE_PATH):
                raise Rejected(404, "unknown registration operation")
            binding = self.server.relay.authenticate(self.headers)
            if self.headers.get_all(VERSION_HEADER, ["1"]) != ["1"]:
                raise Rejected(400, "Unsupported registration protocol version")
            lengths = self.headers.get_all("Content-Length", [])
            if "Transfer-Encoding" in self.headers or len(lengths) != 1 or not re.fullmatch(r"[0-9]{1,9}", lengths[0]):
                raise Rejected(400, "a single Content-Length is required")
            size = int(lengths[0])
            if not 0 < size <= MAX_BODY:
                raise Rejected(413, "invalid registration body size")
            if len(self.headers.get_all("Content-Type", [])) != 1 or self.headers.get_content_type() != "application/json":
                raise Rejected(415, "expected application/json")
            data = self.rfile.read(size)
            if len(data) != size:
                raise Rejected(400, "incomplete registration body")
            body = json.loads(data.decode("utf-8"), object_pairs_hook=unique_fields, parse_constant=invalid_constant)
            dto = binding.message(self.path, body)
            if binding.expires <= time.time():
                raise Rejected(401, "invalid or expired service credential")
            if self.server.relay.admin.post(self.path, dto, version="1") != "success":
                raise Rejected(502, "registration was not acknowledged")
            self.respond(200, "success")
        except Rejected as error:
            self.respond(error.status, str(error))
        except (ValueError, RecursionError):
            self.respond(400, "invalid registration JSON")
        except RegistrationError:
            self.respond(502, "upstream registration failed")

    def respond(self, status, text):
        data = text.encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", "text/plain; charset=utf-8")
        self.send_header("Content-Length", str(len(data)))
        self.send_header("Cache-Control", "no-store")
        self.send_header(VERSION_HEADER, "1")
        # /instance/beat is a gateway heartbeat and is not exposed to business services.
        self.send_header("X-Shenyu-Register-Capabilities", "metadata,uri,offline")
        if status == 401:
            self.send_header("WWW-Authenticate", "Bearer")
        self.end_headers()
        try:
            self.wfile.write(data)
        except (BrokenPipeError, ConnectionResetError):
            pass

    def log_message(self, format, *args):
        # Request targets and diagnostics may contain unexpected customer data.
        pass


class RelayServer(HTTPServer):
    def __init__(self, config, relay):
        host, port = config.get("listenHost", "127.0.0.1"), config.get("listenPort", 0)
        self.tls = None
        if config.get("tlsCert") or config.get("tlsKey"):
            self.tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
            self.tls.minimum_version = ssl.TLSVersion.TLSv1_2
            self.tls.load_cert_chain(config["tlsCert"], config["tlsKey"])
        elif not loopback(host):
            raise ValueError("TLS is required for a non-loopback listener")
        self.relay = relay
        if ":" in host:
            self.address_family = socket.AF_INET6
        super().__init__((host, port), RelayHandler)

    def get_request(self):
        connection, address = super().get_request()
        connection.settimeout(TIMEOUT_SECONDS)
        if self.tls:
            try:
                connection = self.tls.wrap_socket(connection, server_side=True)
            except OSError:
                connection.close()
                raise
        return connection, address


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--config", required=True, type=Path)
    args = parser.parse_args()
    config = json.loads(args.config.read_text(encoding="utf-8"), object_pairs_hook=unique_fields)
    admin = AdminTransport(config["adminUrl"], os.environ[config["adminUsernameEnv"]], os.environ[config["adminPasswordEnv"]])
    with RelayServer(config, ScopedRelay(config, admin)) as server:
        print("LISTEN", server.server_port, flush=True)
        server.serve_forever()


if __name__ == "__main__":
    try:
        main()
    except (OSError, KeyError, TypeError, ValueError):
        raise SystemExit("Invalid listener, service binding, or Admin configuration") from None
