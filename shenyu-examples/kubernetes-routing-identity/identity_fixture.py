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

"""Private test workload and issuer provisioning for the workload-identity evaluation."""
import json
from concurrent.futures import ThreadPoolExecutor
import subprocess
import tempfile
from pathlib import Path

from cluster_fixture import scripts, wait_until
from identity import AUDIENCE

IDENTITY = "shenyu-8074"
PEER = "shenyu-8074-peer"


def setup_identity(cluster):
    for namespace in (IDENTITY, PEER):
        cluster.create({"apiVersion": "v1", "kind": "Namespace", "metadata": {"name": namespace}})
        cluster.call("-n", namespace, "create", "serviceaccount", "gateway")
        cluster.install_files(namespace, "identity.py")
    cluster.call("-n", IDENTITY, "create", "serviceaccount", "reviewer")
    cluster.call(
        "create",
        "clusterrole",
        "shenyu-8074-review",
        "--verb=create",
        "--resource=tokenreviews.authentication.k8s.io",
    )
    cluster.call(
        "create",
        "clusterrolebinding",
        "shenyu-8074-review",
        "--clusterrole=shenyu-8074-review",
        "--serviceaccount=" + IDENTITY + ":reviewer",
    )
    uid = cluster.read(IDENTITY, "serviceaccount", "gateway")["metadata"]["uid"]
    issuer = json.loads(cluster.call("get", "--raw", "/.well-known/openid-configuration"))["issuer"]
    install_fixture_tls(cluster)
    start_gateways(cluster)
    start_services(cluster, uid, issuer)


def make_ca(workspace, openssl):
    config = workspace / "ca.conf"
    config.write_text(
        "[req]\ndistinguished_name=dn\nx509_extensions=authority\nprompt=no\n"
        "[dn]\nCN=ephemeral-8074-ca\n[authority]\nbasicConstraints=critical,CA:TRUE,pathlen:0\n"
        "keyUsage=critical,keyCertSign,cRLSign\nsubjectKeyIdentifier=hash\nauthorityKeyIdentifier=keyid:always\n"
    )
    openssl(
        "req",
        "-x509",
        "-newkey",
        "rsa:2048",
        "-nodes",
        "-days",
        "2",
        "-config",
        "ca.conf",
        "-keyout",
        "ca.key",
        "-out",
        "ca.crt",
    )


def install_leaf(cluster, workspace, name, openssl):
    dns = f"{name}.{IDENTITY}.svc"
    (workspace / "extensions").write_text(
        f"basicConstraints=critical,CA:FALSE\nsubjectAltName=DNS:{dns}\n"
        "keyUsage=critical,digitalSignature,keyEncipherment\nextendedKeyUsage=serverAuth\n"
        "subjectKeyIdentifier=hash\nauthorityKeyIdentifier=keyid,issuer\n"
    )
    openssl(
        "req",
        "-new",
        "-newkey",
        "rsa:2048",
        "-nodes",
        "-subj",
        "/CN=" + dns,
        "-keyout",
        name + ".key",
        "-out",
        name + ".csr",
    )
    openssl(
        "x509",
        "-req",
        "-in",
        name + ".csr",
        "-CA",
        "ca.crt",
        "-CAkey",
        "ca.key",
        "-CAcreateserial",
        "-days",
        "2",
        "-extfile",
        "extensions",
        "-out",
        name + ".crt",
    )
    cluster.call(
        "-n",
        IDENTITY,
        "create",
        "secret",
        "tls",
        name + "-tls",
        "--cert=" + str(workspace / (name + ".crt")),
        "--key=" + str(workspace / (name + ".key")),
    )


def install_fixture_tls(cluster):
    with tempfile.TemporaryDirectory() as directory:

        def openssl(*args):
            subprocess.run(["openssl", *args], cwd=directory, capture_output=True, check=True)

        workspace = Path(directory)
        make_ca(workspace, openssl)
        for name in ("issuer", "orders"):
            install_leaf(cluster, workspace, name, openssl)
        for namespace in (IDENTITY, PEER):
            cluster.call(
                "-n",
                namespace,
                "create",
                "configmap",
                "fixture-ca",
                "--from-file=ca.crt=" + str(workspace / "ca.crt"),
            )


def start_gateways(cluster):
    code_volume, code_mount = scripts()
    for namespace in (IDENTITY, PEER):
        projection = {
            "name": "identity",
            "projected": {
                "sources": [
                    {"serviceAccountToken": {"path": key, "audience": aud, "expirationSeconds": 600}}
                    for key, aud in (("workload", AUDIENCE), ("other", "different.issuer.fixture"))
                ]
            },
        }
        cert = {"name": "ca", "configMap": {"name": "fixture-ca"}}
        cluster.pod(
            namespace,
            "gateway",
            ["python", "-u", "/fixture/identity.py", "watch-rotation"],
            "gateway",
            volumes=[code_volume, projection, cert],
            mounts=[
                code_mount,
                {"name": "identity", "mountPath": "/var/run/shenyu-identity", "readOnly": True},
                {"name": "ca", "mountPath": "/var/run/fixture-ca", "readOnly": True},
            ],
        )


def start_services(cluster, uid, issuer):
    code_volume, code_mount = scripts()
    # Mount only a projected API token and the API CA in the dedicated reviewer Pod.
    api = {
        "name": "api",
        "projected": {
            "sources": [
                {"serviceAccountToken": {"path": "token", "expirationSeconds": 600}},
                {"configMap": {"name": "kube-root-ca.crt", "items": [{"key": "ca.crt", "path": "ca.crt"}]}},
            ]
        },
    }
    cluster.pod(
        IDENTITY,
        "reviewer",
        ["python", "-u", "/fixture/identity.py", "provider"],
        "reviewer",
        readiness_port=8443,
        volumes=[code_volume, api, {"name": "tls", "secret": {"secretName": "issuer-tls"}}],
        mounts=[
            code_mount,
            {"name": "api", "mountPath": "/var/run/secrets/kubernetes.io/serviceaccount", "readOnly": True},
            {"name": "tls", "mountPath": "/var/run/fixture-tls", "readOnly": True},
        ],
        env=[{"name": "ALLOWED_UID", "value": uid}, {"name": "EXPECTED_ISSUER", "value": issuer}],
    )
    cluster.pod(
        IDENTITY,
        "upstream",
        ["python", "-u", "/fixture/identity.py", "upstream"],
        readiness_port=8443,
        volumes=[
            code_volume,
            {"name": "ca", "configMap": {"name": "fixture-ca"}},
            {"name": "tls", "secret": {"secretName": "orders-tls"}},
        ],
        mounts=[
            code_mount,
            {"name": "ca", "mountPath": "/var/run/fixture-ca", "readOnly": True},
            {"name": "tls", "mountPath": "/var/run/fixture-tls", "readOnly": True},
        ],
    )
    cluster.service(IDENTITY, "issuer", 8443, "reviewer")
    cluster.service(IDENTITY, "orders", 8443, "upstream")
    for namespace, name in (
        (IDENTITY, "gateway"),
        (PEER, "gateway"),
        (IDENTITY, "reviewer"),
        (IDENTITY, "upstream"),
    ):
        cluster.wait_pod(namespace, name)


def run_java_credential(cluster, jar, image):
    if not jar or not image:
        raise ValueError("the master-based credential adapter requires --credential-jar and --java-image")
    cluster.call("-n", IDENTITY, "create", "configmap", "java-probe", "--from-file=probe.jar=" + str(jar))
    projection = {
        "name": "identity",
        "projected": {
            "sources": [
                {"serviceAccountToken": {"path": "workload", "audience": AUDIENCE, "expirationSeconds": 600}}
            ]
        },
    }
    cluster.pod(
        IDENTITY,
        "java-gateway",
        ["sleep", "1800"],
        "gateway",
        image=image,
        volumes=[
            projection,
            {"name": "ca", "configMap": {"name": "fixture-ca"}},
            {"name": "adapter", "configMap": {"name": "java-probe"}},
        ],
        mounts=[
            {"name": "identity", "mountPath": "/var/run/shenyu-identity", "readOnly": True},
            {"name": "ca", "mountPath": "/var/run/fixture-ca", "readOnly": True},
            {"name": "adapter", "mountPath": "/probe", "readOnly": True},
        ],
    )
    cluster.wait_pod(IDENTITY, "java-gateway")
    print(
        cluster.run(
            IDENTITY,
            "java-gateway",
            "java",
            "-XX:ActiveProcessorCount=1",
            "-Xmx48m",
            "-XX:+UseSerialGC",
            "-cp",
            "/probe/probe.jar",
            "WorkloadCredentialProbe",
        ).strip(),
        flush=True,
    )


def revoke_and_measure(cluster, probe):
    def has_live_lease():
        return bool(cluster.run(IDENTITY, "gateway", "cat", "/tmp/lease-issued-marker", quiet=True))

    with ThreadPoolExecutor(max_workers=1) as pool:
        holding = pool.submit(probe, "holding-revocation")
        wait_until(has_live_lease, 12, "existing credential was not issued", interval=0.15)
        cluster.call("-n", IDENTITY, "delete", "serviceaccount", "gateway")
        cluster.run(IDENTITY, "gateway", "touch", "/tmp/workload-revoked")
        holding.result(timeout=12)


def verify_identity(cluster):
    def probe(mode, namespace=IDENTITY):
        data = json.loads(cluster.run(namespace, "gateway", "python", "/fixture/identity.py", mode))
        print(json.dumps(data), flush=True)
        return data

    def ready():
        slices = cluster.read(
            IDENTITY, "endpointslices.discovery.k8s.io", selector="kubernetes.io/service-name=issuer"
        )
        return any(
            e.get("conditions", {}).get("ready") is True
            for s in slices["items"]
            for e in (s.get("endpoints") or [])
        )

    wait_until(ready, 60, "issuer not ready")
    probe("use")
    probe("wrong-audience")
    probe("wrong-namespace", PEER)
    probe("expiry")
    cluster.call(
        "-n",
        IDENTITY,
        "patch",
        "service",
        "issuer",
        "--type=merge",
        "-p",
        '{"spec":{"selector":{"fixture":"offline"}}}',
    )
    try:
        wait_until(lambda: not ready(), 45, "issuer still routable")
        probe("outage")
    finally:
        cluster.call(
            "-n",
            IDENTITY,
            "patch",
            "service",
            "issuer",
            "--type=merge",
            "-p",
            '{"spec":{"selector":{"fixture":"reviewer"}}}',
        )
    wait_until(ready, 45, "issuer did not recover")

    def rotated():
        info = cluster.run(IDENTITY, "gateway", "cat", "/tmp/rotation", quiet=True).strip()
        if info:
            print(info, flush=True)
        return bool(info)

    wait_until(rotated, 850, "same-pod token rotation did not occur within the bound")
    probe("use")
    revoke_and_measure(cluster, probe)
    wait_until(
        lambda: bool(
            cluster.run(IDENTITY, "gateway", "python", "/fixture/identity.py", "revoked", quiet=True)
        ),
        85,
        "revocation not observed",
    )
    probe("revoked")
