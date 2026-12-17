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

"""Small kubectl helpers restricted to disposable shenyu-8074 kind contexts."""
import json
import re
import subprocess
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent


class Cluster:
    def __init__(self, kubeconfig, image):
        self.args = ["kubectl", "--kubeconfig", str(kubeconfig)]
        context = self.call("config", "current-context").strip()
        if not re.fullmatch(r"kind-shenyu-8074(?:-[a-z0-9-]+)?", context):
            raise ValueError("use a dedicated kind-shenyu-8074 context")
        self.image = image

    def call(self, *args, input_text=None, timeout=60, quiet=False):
        result = subprocess.run(
            self.args + ["--request-timeout=" + str(max(timeout - 2, 1)) + "s"] + list(args),
            input=input_text,
            text=True,
            capture_output=True,
            timeout=timeout,
        )
        if result.returncode:
            if quiet:
                return ""
            # Never propagate request bodies, token files or connection credentials.
            detail = "sensitive operation failed" if "secret" in args else result.stderr[:300]
            raise RuntimeError("kubectl command failed: " + " ".join(args[:3]) + "; " + detail)
        return result.stdout

    def create(self, spec):
        self.call("create", "-f", "-", input_text=json.dumps(spec))

    def install_files(self, namespace, *names):
        self.call(
            "-n",
            namespace,
            "create",
            "configmap",
            "scripts",
            *["--from-file=" + str(ROOT / name) for name in names]
        )

    def pod(
        self,
        namespace,
        name,
        command,
        service_account=None,
        volumes=(),
        mounts=(),
        env=(),
        image=None,
        readiness_port=None,
    ):
        spec = {
            "automountServiceAccountToken": False,
            "containers": [
                {
                    "name": "fixture",
                    "image": image or self.image,
                    "imagePullPolicy": "IfNotPresent",
                    "command": command,
                    "env": list(env),
                    "volumeMounts": list(mounts),
                    "resources": {
                        "requests": {"memory": "12Mi", "cpu": "5m"},
                        "limits": {"memory": "192Mi" if image else "64Mi", "cpu": "300m"},
                    },
                    "securityContext": {"allowPrivilegeEscalation": False, "capabilities": {"drop": ["ALL"]}},
                }
            ],
            "volumes": list(volumes),
            "securityContext": {
                "runAsNonRoot": True,
                "runAsUser": 65534,
                "seccompProfile": {"type": "RuntimeDefault"},
            },
        }
        if readiness_port is not None:
            spec["containers"][0]["readinessProbe"] = {
                "tcpSocket": {"port": readiness_port},
                "periodSeconds": 1,
            }
        if service_account:
            spec["serviceAccountName"] = service_account
        self.create(
            {
                "apiVersion": "v1",
                "kind": "Pod",
                "metadata": {"namespace": namespace, "name": name, "labels": {"fixture": name}},
                "spec": spec,
            }
        )

    def wait_pod(self, namespace, name):
        self.call(
            "-n", namespace, "wait", "--for=condition=Ready", "pod/" + name, "--timeout=120s", timeout=135
        )

    def read(self, namespace, object_type, name=None, selector=None):
        args = ["-n", namespace, "get", object_type]
        if name:
            args.append(name)
        if selector:
            args += ["-l", selector]
        return json.loads(self.call(*args, "-o", "json"))

    def run(self, namespace, pod, *args, data=None, quiet=False):
        return self.call("-n", namespace, "exec", "-i", pod, "--", *args, input_text=data, quiet=quiet)

    def service(self, namespace, name, port, target=None):
        spec = {"ports": [{"name": "http", "port": port, "targetPort": port}]}
        if target:
            spec["selector"] = {"fixture": target}
        self.create(
            {
                "apiVersion": "v1",
                "kind": "Service",
                "metadata": {"namespace": namespace, "name": name},
                "spec": spec,
            }
        )


def scripts():
    return {"name": "scripts", "configMap": {"name": "scripts"}}, {
        "name": "scripts",
        "mountPath": "/fixture",
        "readOnly": True,
    }


def wait_until(fn, timeout, why, interval=2):
    until = time.monotonic() + timeout
    while time.monotonic() < until:
        if fn():
            return
        time.sleep(interval)
    raise RuntimeError(why)
