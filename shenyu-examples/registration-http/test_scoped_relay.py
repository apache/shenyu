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

import http.client
import json
import os
import secrets
import ssl
import threading
import time
import unittest
from pathlib import Path
from unittest.mock import Mock, patch

from registration_client import METADATA_PATH, OFFLINE_PATH, RegistrationClient, RegistrationError, URI_PATH, VERSION_HEADER
from scoped_relay import Binding, MAX_BODY, RelayServer, ScopedRelay


def service_binding(token_env, namespace, host_port):
    return dict(tokenEnv=token_env, expiresAt=int(time.time()) + 600, namespaceId=namespace,
                appName="orders", contextPath="/orders", paths=["/orders/detail"],
                host="127.0.0.1", port=host_port)


class ScopedRelayTest(unittest.TestCase):
    def setUp(self):
        self.alpha = service_binding("ALPHA_SERVICE_TOKEN", "namespace-a", 18089)
        self.beta = service_binding("BETA_SERVICE_TOKEN", "namespace-b", 18090)
        self.secret = secrets.token_urlsafe(32)
        self.other_secret = secrets.token_urlsafe(32)
        environment = patch.dict(os.environ, {self.alpha["tokenEnv"]: self.secret,
                                               self.beta["tokenEnv"]: self.other_secret})
        environment.start()
        self.addCleanup(environment.stop)
        self.admin = Mock()
        self.admin.post.return_value = "success"
        self.config = {"bindings": [self.alpha, self.beta]}
        relay = ScopedRelay(self.config, self.admin)
        self.server = self.start_server(self.config, relay)
        self.url = "http://127.0.0.1:" + str(self.server.server_port)
        self.target = {key: self.alpha[key] for key in ("namespaceId", "appName", "contextPath", "host", "port")}
        self.uri = dict(self.target, rpcType="http", protocol="http://")

    def start_server(self, config, relay):
        server = RelayServer(config, relay)
        self.addCleanup(server.server_close)
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.01})
        thread.start()
        self.addCleanup(thread.join)
        self.addCleanup(server.shutdown)
        return server

    def post(self, path, body, extra=(), token=None, encoded=None, method="POST"):
        data = json.dumps(body).encode() if encoded is None else encoded
        conn = http.client.HTTPConnection("127.0.0.1", self.server.server_port, timeout=2)
        try:
            conn.putrequest(method, path)
            conn.putheader("Authorization", "Bearer " + (self.secret if token is None else token))
            conn.putheader("Content-Type", "application/json")
            conn.putheader("Content-Length", str(len(data)))
            for key, value in extra:
                conn.putheader(key, value)
            conn.endheaders(data)
            reply = conn.getresponse()
            return reply.status, reply.read(), dict(reply.getheaders())
        finally:
            conn.close()

    def test_uri_defaults_missing_and_null_event_to_register(self):
        for fields in ({}, {"eventType": None}):
            with self.subTest(fields=fields):
                self.admin.post.reset_mock()
                status, body, _ = self.post(URI_PATH, {**self.uri, **fields})
                self.assertEqual((200, b"success"), (status, body))
                self.admin.post.assert_called_once_with(URI_PATH, dict(self.uri, eventType="REGISTER"), version="1")

    def test_uri_rejects_other_empty_event_values(self):
        for event in ("", False):
            with self.subTest(event=event):
                self.assertEqual(400, self.post(URI_PATH, dict(self.uri, eventType=event))[0])
        self.admin.post.assert_not_called()

    def test_offline_requires_the_event_the_receiver_dispatches(self):
        for event in ("DELETED", None):
            with self.subTest(event=event):
                self.assertEqual(400, self.post(OFFLINE_PATH, dict(self.target, rpcType="http", eventType=event))[0])
        self.admin.post.assert_not_called()

    def test_client_lifecycle_messages(self):
        client = RegistrationClient(self.url, self.secret)
        client.publish("register", self.target, "/orders/detail")
        client.publish("heartbeat", self.target)
        client.publish("offline", self.target)
        calls = self.admin.post.call_args_list
        self.assertEqual([c.args[0] for c in calls], [METADATA_PATH, URI_PATH, URI_PATH, OFFLINE_PATH])
        self.assertEqual([c.args[1].get("eventType") for c in calls], [None, "REGISTER", "HEARTBEAT", "OFFLINE"])
        self.assertEqual(calls[0].args[1]["ruleName"], "/orders/detail")
        self.assertEqual(calls[2].args[1]["instanceInfo"], "{}")
        self.assertTrue(all(c.kwargs == {"version": "1"} for c in calls))

    def test_independent_credentials_and_bound_namespaces(self):
        beta = dict(self.uri, namespaceId=self.beta["namespaceId"], port=self.beta["port"])
        self.assertEqual(self.post(URI_PATH, self.uri)[0], 200)
        self.assertEqual(self.post(URI_PATH, beta, token=self.other_secret)[0], 200)
        self.admin.reset_mock()
        for wrong in [beta, dict(self.uri, appName="another"), dict(self.uri, contextPath="/other"),
                      dict(self.uri, port=True), dict(self.uri, host="elsewhere"), dict(self.uri, rpcType="dubbo")]:
            with self.subTest(wrong=wrong):
                self.assertEqual(self.post(URI_PATH, wrong)[0], 403)
        self.assertEqual(self.post(URI_PATH, self.uri, token=self.other_secret)[0], 403)
        self.admin.post.assert_not_called()

    def test_routes_options_and_lifecycle_operations_are_limited(self):
        metadata = dict(self.uri, path="/orders/detail")
        for path, body, status in [
            (METADATA_PATH, dict(metadata, path="/orders/all"), 403),
            (METADATA_PATH, dict(metadata, pluginNames=["rewrite"]), 400),
            (METADATA_PATH, dict(metadata, addPrefixed=True), 400),
            (URI_PATH, dict(self.uri, protocol="https://"), 403),
            (URI_PATH, dict(self.uri, eventType="OFFLINE"), 400),
            (OFFLINE_PATH, dict(self.uri, eventType="REGISTER"), 400),
            (OFFLINE_PATH, self.uri, 400),
            ("/platform/login", self.uri, 404),
            (METADATA_PATH + "?override=true", metadata, 404),
        ]:
            with self.subTest(path=path, body=body):
                self.assertEqual(self.post(path, body)[0], status)
        self.admin.post.assert_not_called()
        success = dict(metadata, ruleName="legacy-rule-name", rpcExt="outside-profile", notes="not forwarded")
        status, body, headers = self.post(METADATA_PATH, success)
        self.assertEqual((status, body), (200, b"success"))
        self.assertEqual(headers[VERSION_HEADER], "1")
        self.assertEqual(headers["X-Shenyu-Register-Capabilities"], "metadata,uri,offline")
        sent = self.admin.post.call_args.args[1]
        self.assertEqual(sent["ruleName"], metadata["path"])
        self.assertNotIn("rpcExt", sent)
        self.assertNotIn("notes", sent)

    def test_invalid_json_auth_versions_and_limits(self):
        for extra, token, data, status in [
            ([], "unknown", b"{}", 401),
            ([("Authorization", "Bearer " + self.secret)], self.secret, b"{}", 401),
            ([(VERSION_HEADER, "")], self.secret, b"{}", 400),
            ([(VERSION_HEADER, "2")], self.secret, b"{}", 400),
            ([(VERSION_HEADER, "1"), (VERSION_HEADER, "1")], self.secret, b"{}", 400),
            ([], self.secret, b'{"x":1,"x":2}', 400),
            ([], self.secret, b'{"x":NaN}', 400),
            ([], self.secret, b"[]", 400),
            ([], self.secret, b"{", 400),
            ([], self.secret, b"[" * 1500, 400),
            ([], self.secret, b" " * (MAX_BODY + 1), 413),
        ]:
            with self.subTest(status=status, length=len(data)):
                self.assertEqual(self.post(URI_PATH, {}, extra, token, data)[0], status)
        with patch("scoped_relay.time.time", return_value=self.alpha["expiresAt"]):
            self.assertEqual(self.post(URI_PATH, self.uri)[0], 401)
        self.admin.post.assert_not_called()

    def test_failure_is_sanitized_and_never_replayed(self):
        self.admin.post.side_effect = RegistrationError(503, "private provider detail")
        status, body, _ = self.post(URI_PATH, self.uri)
        self.assertEqual((status, body), (502, b"upstream registration failed"))
        self.assertEqual(self.admin.post.call_count, 1)

    def test_tls_listener_with_existing_gateway_certificate(self):
        resources = (Path(__file__).resolve().parents[2] / "shenyu-spring-boot-starter" /
                     "shenyu-spring-boot-starter-gateway/src/test/resources/ssl")
        cert = str(resources / "localhost-cert.pem")
        config = dict(self.config, tlsCert=cert, tlsKey=str(resources / "localhost-key.pem"))
        server = self.start_server(config, self.server.relay)
        connection = http.client.HTTPSConnection("127.0.0.1", server.server_port,
                                                 context=ssl.create_default_context(cafile=cert), timeout=2)
        try:
            connection.request("POST", URI_PATH, json.dumps(self.uri).encode(),
                               {"Authorization": "Bearer " + self.secret, "Content-Type": "application/json"})
            reply = connection.getresponse()
            self.assertEqual((reply.status, reply.read()), (200, b"success"))
        finally:
            connection.close()

    def test_invalid_operator_bindings_and_listener(self):
        for change in [{"contextPath": "/"}, {"paths": ["/outside/test"]}, {"paths": ["/orders/*"]},
                       {"paths": ["/orders/../escape"]}, {"port": True}, {"host": 17}]:
            with self.subTest(change=change), self.assertRaises(ValueError):
                Binding(dict(self.alpha, **change))
        conflicting = dict(self.beta, namespaceId=self.alpha["namespaceId"], appName="another-service")
        with self.assertRaises(ValueError):
            ScopedRelay({"bindings": [self.alpha, conflicting]}, self.admin)
        with self.assertRaises(ValueError):
            RelayServer({"listenHost": "0.0.0.0"}, self.server.relay)


if __name__ == "__main__":
    unittest.main()
