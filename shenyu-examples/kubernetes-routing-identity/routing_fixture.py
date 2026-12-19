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

"""Drive ShenYu's eligibility and affinity policies with Kubernetes API snapshots."""
import json
import subprocess
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager

from cluster_fixture import scripts, wait_until
from topology import MAX_AGE, endpoint_facts

ROUTING = "shenyu-8074-routing"
MANAGER = "shenyu-eval"


def start_backends(cluster, namespace):
    cluster.create({"apiVersion": "v1", "kind": "Namespace", "metadata": {"name": namespace}})
    cluster.install_files(namespace, "topology.py")
    volume, mount = scripts()
    cluster.service(namespace, "orders", 8080)
    for pod in ("backend-a", "backend-b"):
        cluster.pod(
            namespace,
            pod,
            ["python", "-u", "/fixture/topology.py", "backend"],
            volumes=[volume],
            mounts=[mount],
            readiness_port=8080,
        )
        cluster.wait_pod(namespace, pod)


def endpoint(address, zone=None, ready=True):
    item = {"addresses": [address], "conditions": {"ready": ready, "serving": ready, "terminating": False}}
    if zone:
        item["zone"] = zone
    return item


def discover(cluster, namespace):
    def ip(name):
        return cluster.read(namespace, "pod", name)["status"]["podIP"]

    local_ip, remote_ip = ip("backend-a"), ip("backend-b")
    uid = cluster.read(namespace, "service", "orders")["metadata"]["uid"]
    node_name = cluster.read(namespace, "pod", "backend-a")["spec"]["nodeName"]
    cluster.call("label", "node", node_name, "topology.kubernetes.io/zone=zone-a", "--overwrite")
    node = json.loads(cluster.call("get", "node", node_name, "-o", "json"))
    source = {
        "namespace": namespace,
        "service": "orders",
        "serviceUid": uid,
        "manager": MANAGER,
        "zone": node["metadata"]["labels"]["topology.kubernetes.io/zone"],
    }
    admitted = [local_ip + ":8080", remote_ip + ":8080"]
    item = {
        "apiVersion": "discovery.k8s.io/v1",
        "kind": "EndpointSlice",
        "metadata": {
            "name": "orders-zones",
            "namespace": namespace,
            "labels": {
                "kubernetes.io/service-name": "orders",
                "endpointslice.kubernetes.io/managed-by": MANAGER,
            },
            "ownerReferences": [{"apiVersion": "v1", "kind": "Service", "name": "orders", "uid": uid}],
        },
        "addressType": "IPv4",
        "ports": [{"name": "http", "protocol": "TCP", "port": 8080}],
        "endpoints": [endpoint(local_ip, "zone-a"), endpoint(remote_ip, "zone-b")],
    }
    cluster.create(item)
    return source, admitted, local_ip, remote_ip


def gateway_candidates(master_classpath, selection):
    result = subprocess.run(
        ["java", "-cp", master_classpath.read_text().strip(), "MasterRouting"],
        input=json.dumps(selection),
        capture_output=True,
        text=True,
        check=True,
        timeout=20,
    )
    marker = "SHENYU_EVALUATED_POOL "
    lines = [line[len(marker) :] for line in result.stdout.splitlines() if line.startswith(marker)]
    if len(lines) != 1:
        raise RuntimeError("missing master routing result")
    return json.loads(lines[0])


def backend_request(cluster, action, addresses):
    output = cluster.run(
        ROUTING, "backend-a", "python", "/fixture/topology.py", action, data=json.dumps(addresses)
    )
    return json.loads(output)


@contextmanager
def occupy(cluster, addresses):
    # Keep one real request in flight per occupied backend. Capacity observations come over HTTP.
    with ThreadPoolExecutor(max_workers=len(addresses)) as workers:
        active = [workers.submit(backend_request, cluster, "hold", [address]) for address in addresses]
        try:
            wait_until(
                lambda: all(
                    state == "busy" for state in backend_request(cluster, "capacity", addresses).values()
                ),
                10,
                "work slots did not fill",
                interval=0.2,
            )
            yield
        finally:
            backend_request(cluster, "release", addresses)
            for request in active:
                request.result()


def check(cluster, source, admitted, master_classpath, case, expected, target=None, **changes):
    namespace = source["namespace"]
    snapshot = cluster.read(
        namespace, "endpointslices.discovery.k8s.io", selector="kubernetes.io/service-name=orders"
    )
    zones, unready, draining = endpoint_facts(snapshot, source)
    fresh = 0 <= changes.get("snapshotAgeSeconds", 0) <= MAX_AGE
    order = changes.get("eligible", admitted)
    endpoints = [
        {
            "address": addr,
            "zone": zones.get(addr) if fresh else None,
            "ready": addr not in unready,
            "draining": addr in draining,
            "cohort": "canary" if addr == admitted[1] else "stable",
        }
        for addr in order
        if addr in zones
    ]
    selection = {
        "endpoints": endpoints,
        "overloaded": [
            addr
            for addr, state in backend_request(cluster, "capacity", list(zones)).items()
            if state == "busy"
        ],
        "zone": source["zone"],
        "cohort": changes.get("cohort"),
        "affinity": changes.get("affinity"),
        "strictAffinity": changes.get("strictAffinity", False),
    }
    evaluated = gateway_candidates(master_classpath, selection)
    actual = backend_request(cluster, "dispatch", evaluated)
    assert actual.get("backend") == target and actual["candidates"] == expected, (case, actual, expected)
    print(json.dumps({"case": case, "selectedBackend": target, "candidateCount": len(expected)}), flush=True)


def routing(cluster, master_classpath):
    namespace = ROUTING
    start_backends(cluster, namespace)
    source, admitted, local_ip, remote_ip = discover(cluster, namespace)

    def run(case, expected, target=None, **changes):
        check(cluster, source, admitted, master_classpath, case, expected, target, **changes)

    run("healthy local", admitted[:1], "backend-a")
    with occupy(cluster, admitted[:1]):
        run("local overloaded", admitted[1:], "backend-b")
        run("strict unavailable", [], affinity=admitted[0], strictAffinity=True)
    run("canary excluded local", admitted[1:], "backend-b", cohort="canary")
    run("remote affinity", admitted[1:], "backend-b", affinity=admitted[1])
    with occupy(cluster, admitted):
        run("all saturated", [])
    run(
        "stale hints",
        list(reversed(admitted)),
        "backend-b",
        eligible=list(reversed(admitted)),
        snapshotAgeSeconds=16,
    )
    run(
        "future observation",
        list(reversed(admitted)),
        "backend-b",
        eligible=list(reversed(admitted)),
        snapshotAgeSeconds=-1,
    )

    def replace_endpoints(items):
        cluster.call(
            "-n",
            namespace,
            "patch",
            "endpointslice",
            "orders-zones",
            "--type=merge",
            "-p",
            json.dumps({"endpoints": items}),
        )

    replace_endpoints([endpoint(local_ip, "zone-a", False), endpoint(remote_ip, "zone-b")])
    run("local zone loss", admitted[1:], "backend-b")
    run("stale hints with failed local", admitted[1:], "backend-b", snapshotAgeSeconds=16)
    terminating = endpoint(local_ip, "zone-a")
    terminating["conditions"]["terminating"] = True
    replace_endpoints([terminating, endpoint(remote_ip, "zone-b")])
    run("draining local with affinity", admitted[1:], "backend-b", affinity=admitted[0])
    replace_endpoints([endpoint(remote_ip, "zone-b")])
    run("removed endpoint", admitted[1:], "backend-b")
    replace_endpoints([endpoint(local_ip), endpoint(remote_ip)])
    run("no topology", list(reversed(admitted)), "backend-b", eligible=list(reversed(admitted)))
