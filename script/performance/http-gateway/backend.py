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

"""Echo a unique request ID so the load driver can check each primary result."""
import os
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

MODE = os.getenv("MODE", "primary")


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    disable_nagle_algorithm = True

    def do_GET(self):
        mirrored = self.headers.get("X-Shenyu-Shadow") == "true"
        if MODE != "primary":
            print(("mirror " if mirrored else "missing-marker ") + self.path)
        if MODE == "slow":
            time.sleep(0.08)
        if MODE == "timeout":
            time.sleep(0.4)
        payload = ("echo:" + self.path).encode()
        self.send_response(503 if MODE == "error" else 200)
        self.send_header("Content-Type", "text/plain")
        self.send_header("Content-Length", str(len(payload)))
        self.send_header("X-Route", MODE if not mirrored else "mirror")
        self.end_headers()
        try:
            self.wfile.write(payload)
        except (BrokenPipeError, ConnectionResetError):
            self.close_connection = True

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    ThreadingHTTPServer.request_queue_size = 128
    ThreadingHTTPServer(("0.0.0.0", 8080), Handler).serve_forever()
