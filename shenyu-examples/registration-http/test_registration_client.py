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

import json
import unittest
from unittest.mock import Mock

from registration_client import AdminTransport, RegistrationError, URI_PATH


class AdminTransportTest(unittest.TestCase):
    def setUp(self):
        self.transport = AdminTransport("http://127.0.0.1:9095", "user", "test")
        self.endpoint = self.transport.endpoint = Mock()

    @staticmethod
    def login(token):
        return 200, json.dumps({"code": 200, "data": {"token": token}}).encode()

    def test_renews_once_after_pre_dispatch_authentication_rejection(self):
        observed = []
        replies = iter([self.login("first"), (401, b""), self.login("renewed"), (200, b"success")])

        def send(path, payload, headers):
            observed.append((path, headers.copy()))
            return next(replies)

        self.endpoint.send.side_effect = send
        self.assertEqual("success", self.transport.post(URI_PATH, {}))
        self.assertEqual(["/platform/login", URI_PATH, "/platform/login", URI_PATH],
                         [path for path, _ in observed])
        self.assertEqual(["first", "renewed"], [h["X-Access-Token"] for _, h in observed if h])

    def test_ambiguous_delivery_is_not_retried(self):
        self.endpoint.send.side_effect = [self.login("test-token"), RegistrationError(0, "DELIVERY_UNKNOWN")]
        with self.assertRaisesRegex(RegistrationError, "DELIVERY_UNKNOWN"):
            self.transport.post(URI_PATH, {})
        self.assertEqual(2, self.endpoint.send.call_count)

    def test_error_envelope_is_not_an_acknowledgement(self):
        self.endpoint.send.side_effect = [self.login("test-token"), (200, b'{"code":500}')]
        with self.assertRaisesRegex(RegistrationError, "REGISTRATION_REJECTED"):
            self.transport.post(URI_PATH, {})
        self.assertEqual(2, self.endpoint.send.call_count)

    def test_failed_renewal_and_invalid_login_stop_before_dispatch(self):
        self.endpoint.send.side_effect = [self.login("first"), (401, b"expired"), (200, b'{"code":500}')]
        with self.assertRaisesRegex(RegistrationError, "ADMIN_LOGIN_REJECTED"):
            self.transport.post(URI_PATH, {})
        self.assertEqual(3, self.endpoint.send.call_count)


if __name__ == "__main__":
    unittest.main()
