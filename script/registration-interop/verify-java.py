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

"""Verify the bundled Java HTTP example against a disposable local Admin and gateway."""

import argparse
import json
import os
from pathlib import Path
import socket
import subprocess
import tempfile
from urllib.parse import urlencode
from uuid import uuid4

from verify_runtime import Observer, await_value, fetch, local_url, unavailable_route


def verify(args):
    username = os.environ["SHENYU_REGISTRATION_USERNAME"]
    password = os.environ["SHENYU_REGISTRATION_PASSWORD"]
    observer = Observer(args.admin, args.namespace)
    context = "/reg-java-" + uuid4().hex[:10]
    user_id = uuid4().hex
    route = "/test/findByUserId?" + urlencode({"userId": user_id})
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]

    def business(url):
        status, body = fetch(url)
        if status == 200 and isinstance(body, dict) and body.get("userId") == user_id:
            return body

    def stop(producer):
        if producer.poll() is None:
            producer.terminate()
            try:
                producer.wait(timeout=30)
            except subprocess.TimeoutExpired:
                producer.kill()
                producer.wait()
                raise RuntimeError("Java producer did not shut down gracefully")

    options = [f"--server.port={port}", "--server.address=127.0.0.1", f"--shenyu.namespace={args.namespace}",
               f"--shenyu.register.serverLists={args.admin}", f"--shenyu.client.http.props.contextPath={context}",
               f"--shenyu.client.http.props.appName={context[1:]}", "--shenyu.client.http.props.host=127.0.0.1",
               f"--shenyu.client.http.props.port={port}", "--shenyu.discovery.type=local",
               "--logging.level.org.apache.shenyu.register.common.utils.RegisterUtils=WARN"]
    env = {**os.environ, "SHENYU_REGISTER_PROPS_USERNAME": username, "SHENYU_REGISTER_PROPS_PASSWORD": password}
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if os.environ.get("JAVA_HOME") else "java"
    with tempfile.TemporaryDirectory(prefix="shenyu-java-registration-") as temp, tempfile.TemporaryFile() as log:
        producer = subprocess.Popen([java, "-Xms512m", "-Xmx768m", "-XX:ActiveProcessorCount=4",
                                     "-jar", str(args.producer_jar.resolve()), *options], cwd=temp, env=env,
                                    stdout=log, stderr=subprocess.STDOUT)
        try:
            backend = await_value("Java HTTP backend", lambda: business(f"http://127.0.0.1:{port}" + route), producer)
            bound = await_value("persisted Divide selector", lambda: observer.selectors(context), producer)[0]
            await_value("persisted route rules", lambda: observer.page("/rule", selectorId=bound["id"]), producer)
            target = f"127.0.0.1:{port}"
            await_value("registered upstream", lambda: any(row["url"] == target for row in
                        (observer.upstreams(bound["id"]) or [])), producer)
            gateway = await_value("real gateway response", lambda: business(args.gateway + context + route), producer)
            if backend != gateway:
                raise AssertionError("Gateway returned a different Java business response")
            first = await_value("persisted heartbeat", lambda: observer.heartbeat(port), producer)
            renewed = await_value("newer persisted heartbeat", lambda: (last if (last := observer.heartbeat(port)) and
                                  last > first else None), producer)
            stop(producer)
            await_value("offline upstream removal", lambda: observer.upstreams(bound["id"]) == [])
            offline = await_value("gateway convergence after offline",
                                  lambda: unavailable_route(args.gateway + context + route))
        finally:
            stop(producer)
    return {"direct_and_gateway_http_status": 200, "gateway_body": gateway, "heartbeat_before": first,
            "heartbeat_after": renewed, "offline_upstreams": [], "gateway_after_offline": offline}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--admin", type=local_url, required=True)
    parser.add_argument("--gateway", type=local_url, required=True)
    parser.add_argument("--namespace", required=True)
    parser.add_argument("--producer-jar", type=Path, required=True)
    print(json.dumps(verify(parser.parse_args()), ensure_ascii=False, sort_keys=True))
