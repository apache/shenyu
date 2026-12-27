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

"""Isolated evaluation provider: audience-restricted TokenReview and target-specific short leases."""

import argparse
import base64
import hashlib
import http.client
import json
import os
import secrets
import signal
import ssl
import time
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path

AUDIENCE = "shenyu-8074.fixture"
TARGET = "fixture-orders:read"
LEASE_SECONDS = 4
MAX_LEASES = 32
SA = Path("/var/run/secrets/kubernetes.io/serviceaccount")
WORKLOAD = Path("/var/run/shenyu-identity")
TLS = Path("/var/run/fixture-tls")
ISSUER = "issuer.shenyu-8074.svc"
UPSTREAM = "orders.shenyu-8074.svc"
TRUST = Path("/var/run/fixture-ca/ca.crt")


def post(host, port, route, ctx, token, body=b""):
    con = http.client.HTTPSConnection(host, port, timeout=3, context=ctx)
    try:
        con.request(
            "POST", route, body, {"Authorization": "Bearer " + token, "Content-Type": "application/json"}
        )
        r = con.getresponse()
        content = r.read(16385)
        if len(content) > 16384:
            raise ValueError("overlong response")
        return r.status, content
    finally:
        con.close()


def review(token, ctx, uid, issuer):
    payload = {
        "apiVersion": "authentication.k8s.io/v1",
        "kind": "TokenReview",
        "spec": {"token": token, "audiences": [AUDIENCE]},
    }
    code, body = post(
        "kubernetes.default.svc",
        443,
        "/apis/authentication.k8s.io/v1/tokenreviews",
        ctx,
        (SA / "token").read_text().strip(),
        json.dumps(payload).encode(),
    )
    if code != 201:
        raise OSError("review unavailable")
    status = json.loads(body).get("status", {})
    user = status.get("user", {})
    if (
        status.get("authenticated") is not True
        or AUDIENCE not in status.get("audiences", [])
        or user.get("username") != "system:serviceaccount:shenyu-8074:gateway"
        or user.get("uid") != uid
    ):
        return 0
    # The authenticated issuer is the configured cluster. Read claims only after the successful review.
    parts = token.split(".")
    if len(parts) != 3:
        return 0
    try:
        claims = json.loads(base64.urlsafe_b64decode(parts[1] + "=" * (-len(parts[1]) % 4)))
    except (ValueError, UnicodeError):
        return 0
    if claims.get("iss") != issuer or type(claims.get("exp")) is not int:
        return 0
    return max(0, min(LEASE_SECONDS, claims["exp"] - time.time()))


class Provider(BaseHTTPRequestHandler):
    timeout = 3

    def do_POST(self):
        code, data = 403, b""
        candidate = self.headers.get("Authorization", "").split(" ", 1)
        if len(candidate) != 2 or candidate[0] != "Bearer" or len(candidate[1]) > 8192:
            self.reply(401, b"")
            return
        token = candidate[1]
        self.server.leases = {k: e for k, e in self.server.leases.items() if e > time.monotonic()}
        if self.path == "/exchange/" + TARGET:
            try:
                duration = review(token, self.server.api_ctx, self.server.allowed_uid, self.server.issuer)
                if duration > 0:
                    if len(self.server.leases) >= MAX_LEASES:
                        code = 429
                    else:
                        bearer = secrets.token_urlsafe(32)
                        self.server.leases[bearer] = time.monotonic() + duration
                        code, data = 200, bearer.encode()
            except (OSError, ValueError, http.client.HTTPException):
                code = 503
        elif self.path == "/introspect/" + TARGET and self.server.leases.get(token, 0) > time.monotonic():
            code = 200
        self.reply(code, data)

    def reply(self, code, data):
        self.send_response(code)
        self.send_header("Cache-Control", "no-store")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def log_message(self, fmt, *args):
        pass


class ProtectedTarget(Provider):
    def do_POST(self):
        if self.path != "/invoke/" + TARGET:
            self.reply(403, b"")
            return
        raw = self.headers.get("Authorization", "").split(" ", 1)
        if len(raw) != 2 or raw[0] != "Bearer" or len(raw[1]) > 128:
            self.reply(403, b"")
            return
        try:
            status, _ = post(ISSUER, 8443, "/introspect/" + TARGET, self.server.issuer_ctx, raw[1])
        except (OSError, http.client.HTTPException):
            self.reply(503, b"")
            return
        self.reply(200, b"orders") if status == 200 else self.reply(403, b"")


class TlsFixtureServer(HTTPServer):
    def get_request(self):
        connection, address = super().get_request()
        connection.settimeout(3)
        try:
            return self.tls.wrap_socket(connection, server_side=True), address
        except OSError:
            connection.close()
            raise


def serve(mode):
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.minimum_version = ssl.TLSVersion.TLSv1_2
    context.load_cert_chain(str(TLS / "tls.crt"), str(TLS / "tls.key"))
    handler = Provider if mode == "provider" else ProtectedTarget
    with TlsFixtureServer(("0.0.0.0", 8443), handler) as server:
        server.tls = context
        if mode == "provider":
            server.leases = {}
            server.allowed_uid = os.environ["ALLOWED_UID"]
            server.issuer = os.environ["EXPECTED_ISSUER"]
            server.api_ctx = ssl.create_default_context(cafile=str(SA / "ca.crt"))
        else:
            server.issuer_ctx = ssl.create_default_context(cafile=str(TRUST))
        server.serve_forever()


def observe_revoked_lease(use, lease):
    # Only this process holds the bearer. The markers signal fixture milestones.
    Path("/tmp/lease-issued-marker").write_text("ready")
    until = time.monotonic() + 8
    while not Path("/tmp/workload-revoked").is_file():
        if time.monotonic() >= until:
            raise TimeoutError("revocation did not arrive")
        time.sleep(0.1)
    started = time.monotonic()
    first_status = use(lease, TARGET)
    status = first_status
    while status == 200:
        if time.monotonic() - started > LEASE_SECONDS + 1:
            raise RuntimeError("revoked workload retained its grant beyond the maximum TTL")
        time.sleep(0.2)
        status = use(lease, TARGET)
    if status != 403:
        raise RuntimeError("expected an authorization denial for the expired grant")
    print(
        json.dumps(
            {
                "existingGrantStatusAfterRevocation": first_status,
                "finalGrantStatus": status,
                "secondsUntilRejected": round(time.monotonic() - started, 1),
            }
        ),
        flush=True,
    )


def probe(mode):
    # Reopen each time: kubelet atomically replaces projected volume files.
    path = WORKLOAD / ("other" if mode == "wrong-audience" else "workload")
    token = path.read_text().strip()
    current = ssl.create_default_context(cafile=str(TRUST))
    if mode == "outage":
        try:
            code, _ = post(ISSUER, 8443, "/exchange/" + TARGET, current, token)
        except (OSError, http.client.HTTPException):
            print('{"outcome":"provider-unavailable","grants":0}')
            return
        raise SystemExit("expected issuance outage, got HTTP " + str(code))
    code, lease = post(ISSUER, 8443, "/exchange/" + TARGET, current, token)
    if mode in ("wrong-audience", "wrong-namespace", "revoked"):
        if code != 403:
            raise SystemExit("expected denial, got HTTP " + str(code))
        print(json.dumps({"outcome": mode + "-denied", "grants": 0}))
        return
    if code != 200:
        raise SystemExit("issuance failed with HTTP " + str(code))
    use = lambda ref, target: post(UPSTREAM, 8443, "/invoke/" + target, current, ref)[0]
    lease = lease.decode()
    if (
        use(lease, TARGET) != 200
        or use("not-an-issued-lease", TARGET) != 403
        or use(lease, "another-target") != 403
    ):
        raise SystemExit("target binding or application authorization did not hold")
    if mode == "holding-revocation":
        observe_revoked_lease(use, lease)
        return
    if mode == "expiry":
        time.sleep(LEASE_SECONDS + 1)
        if use(lease, TARGET) != 403:
            raise SystemExit("expired lease was accepted")
    print(json.dumps({"outcome": mode, "target": TARGET}))


def watch_rotation():
    path = WORKLOAD / "workload"
    first = hashlib.sha256(path.read_bytes()).digest()
    started = time.monotonic()
    while hashlib.sha256(path.read_bytes()).digest() == first:
        time.sleep(2)
    result = {"samePodTokenRotatedAfterSeconds": round(time.monotonic() - started)}
    Path("/tmp/rotation").write_text(json.dumps(result))
    signal.pause()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "mode",
        choices=[
            "provider",
            "upstream",
            "watch-rotation",
            "use",
            "expiry",
            "wrong-audience",
            "wrong-namespace",
            "holding-revocation",
            "outage",
            "revoked",
        ],
    )
    command = parser.parse_args().mode
    if command in ("provider", "upstream"):
        serve(command)
    elif command == "watch-rotation":
        watch_rotation()
    else:
        probe(command)
