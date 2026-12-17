<!--
 Licensed to the Apache Software Foundation (ASF) under one or more
 contributor license agreements. See the NOTICE file distributed with
 this work for additional information regarding copyright ownership.
 The ASF licenses this file to You under the Apache License, Version 2.0
 (the "License"); you may not use this file except in compliance with
 the License. You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

 Unless required by applicable law or agreed to in writing, software
 distributed under the License is distributed on an "AS IS" BASIS,
 WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 See the License for the specific language governing permissions and
 limitations under the License.
-->

# Kubernetes routing and workload identity experiments

These examples answer two deployment questions independently. The [zone-routing design](zone-routing-design.md) examines whether a nearby backend can accept the current request. The [workload-identity design](workload-identity-design.md) examines how a gateway Pod acquires a short-lived credential for a specific upstream. Both experiments use an actual Kubernetes API and exercise the Java contracts in this ShenYu checkout. [Evaluation issue #8074](https://github.com/apache/shenyu/issues/8074)

## Prepare the two Java adapters

From the repository root, use a JDK 17, Python 3.9 or newer, OpenSSL, Docker with single-platform image export, kind and kubectl. The reference run used kind v0.33.0, kubectl v1.36.1 and a Kubernetes v1.36.4 control plane on Linux/arm64 containers. Install the kind release binary for your host and check its SHA-256 digest against the release asset. [kind release](https://github.com/kubernetes-sigs/kind/releases/tag/v0.33.0) · [kubectl installation](https://kubernetes.io/docs/tasks/tools/)

```sh
REPO=$(pwd)
EXAMPLE="$REPO/shenyu-examples/kubernetes-routing-identity"
RUN=$(mktemp -d)
chmod 700 "$RUN"

./mvnw -pl shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide -am test \
  -Dtest=DivideStickySessionAffinityTest -Dsurefire.failIfNoSpecifiedTests=false
python3 "$EXAMPLE/prepare_adapters.py" --checkout "$REPO" --out "$RUN/adapters"
```

The preparation script reads the named Surefire report and compiles against the same project classpath. It packages the actual credential API and the Java workload probe into one small JAR for the cluster. The routing adapter stays on the host. Recompile after changing or moving the checkout.

## Create a disposable cluster

Run these commands in the same shell. The runner accepts a private kubeconfig for a `kind-shenyu-8074` context, optionally followed by a hyphen and suffix. Use a new cluster name for each replay. The suffix below uses the shell process ID. Loading an archive for the Docker server's architecture avoids trying to import missing image platforms.

```sh
CLUSTER="shenyu-8074-$$"
KCFG="$RUN/kubeconfig"
NODE='kindest/node:v1.36.4@sha256:099e049362a1526b2db71494e1947aae99bd16290d7c895f2b7ea312e3cbfaed'
PYTHON='python:3.13-alpine@sha256:9ef1a599f863231c3d91e941389bfdc4a2d6070557243d54df1a4e57015b960e'
TEMURIN='eclipse-temurin:17-jdk@sha256:fbe9d94debbe24e529acfe235b98f065edea050a2dc00129b7d86261ce3248c8'
case "$(docker info --format '{{.Architecture}}')" in
  arm64|aarch64) PLATFORM=linux/arm64 ;;
  amd64|x86_64) PLATFORM=linux/amd64 ;;
  *) echo "This example supports arm64 or amd64 Linux containers" >&2; exit 1 ;;
esac

kind create cluster --name "$CLUSTER" --kubeconfig "$KCFG" --image "$NODE" --wait 120s
docker pull --platform "$PLATFORM" "$PYTHON"
docker pull --platform "$PLATFORM" "$TEMURIN"
docker image tag "$PYTHON" shenyu-8074-python:fixture
docker image tag "$TEMURIN" shenyu-8074-java:fixture
docker image save --platform "$PLATFORM" -o "$RUN/python.tar" shenyu-8074-python:fixture
docker image save --platform "$PLATFORM" -o "$RUN/java.tar" shenyu-8074-java:fixture
kind load image-archive --name "$CLUSTER" "$RUN/python.tar"
kind load image-archive --name "$CLUSTER" "$RUN/java.tar"
```

Images are saved by immutable source digest and imported under local fixture tags. Use a fresh cluster for each complete run. Each command below can run alone as the first scenario, or both can run once on the same cluster. The workloads, issuer credentials and RBAC objects exist only in that cluster. [kind image loading](https://kind.sigs.k8s.io/docs/user/quick-start/#loading-an-image-into-your-cluster)

## Exercise zone routing

```sh
python3 "$EXAMPLE/verify.py" --kubeconfig "$KCFG" --image shenyu-8074-python:fixture \
  --master-classpath "$RUN/adapters/master-classpath" routing
```

The driver creates two HTTP backend Pods, a selectorless Service, one owned discovery.k8s.io/v1 EndpointSlice and a Node zone label. The zone labels represent two logical locations on one Node. The adapter publishes candidates through ShenYu's Divide cache, observes eligibility evidence, applies the real routing context and resolves signed sticky cookies. Only then can locality narrow the remaining pool. The fixture sends HTTP to the first selected backend, or skips dispatch for an empty pool. [Routing driver](routing_fixture.py) · [Java adapter](MasterRouting.java)

| Case | Result required by the runner |
| --- | --- |
| Healthy local endpoint | Backend A responds. |
| Local work slot occupied by an in-flight HTTP request | Backend B responds. |
| Strict binding to the busy local endpoint | No upstream dispatch. |
| Canary excludes local A, or valid sticky binding selects remote B | Backend B responds in each case. |
| Both work slots occupied | No upstream dispatch. |
| Stale or future-dated locality observation | Original order B, A is preserved. B responds. |
| Local endpoint unready, including with a stale locality observation | Only B remains eligible. |
| Local endpoint terminating with a reselectable sticky binding | Backend B responds. |
| Local endpoint deleted from discovery | Only B remains eligible. |
| Neither endpoint has a zone | Original order B, A is preserved. |

Inspect current fixture objects with `kubectl --kubeconfig "$KCFG" -n shenyu-8074-routing get endpointslice orders-zones -o yaml`. The last case removes the zone fields. Results report backend Pod names and admitted counts. Physical multi-zone performance and controller watch/re-list behavior require their own evaluation.

## Exercise workload identity

```sh
python3 "$EXAMPLE/verify.py" --kubeconfig "$KCFG" --image shenyu-8074-python:fixture \
  --java-image shenyu-8074-java:fixture --credential-jar "$RUN/adapters/credential-probe.jar" identity
```

Allow about 10–15 minutes for the kubelet to rotate a real projected service-account token. The runner waits for the mounted file to change in the original gateway Pod. It finishes by deleting the fixture ServiceAccount and measuring the remaining life of an existing credential. A new run starts with a fresh cluster.

| Observation | Result required by the runner |
| --- | --- |
| Exact issuer, audience, ServiceAccount UID and target | A projected identity is exchanged. The protected HTTPS upstream accepts its credential. |
| Wrong audience or same-named ServiceAccount in another namespace | Issuance is denied. An invalid credential or a different target is also rejected at the upstream. |
| Java outbound-credential contract | An admitted call completes with HTTP 200 after its generation retires. Further acquisitions, wrong target versions and use after release are rejected. |
| Credential expires or issuer service becomes unreachable | An expired credential is denied. An unavailable issuer yields no new credential. Restoration permits issuance again. |
| Kubelet rotates the token in the same Pod | The replacement file authenticates successfully. |
| ServiceAccount deleted while a credential is in use | After TokenReview observes deletion, new issuance is denied. An existing credential is checked until it returns HTTP 403. |

The fixture provider makes an audience-restricted TokenReview for each exchange and binds issuance to its own preconfigured target. Its single-process store holds at most 32 grants. The upstream introspects each grant over server-authenticated TLS. Certificates and keys are generated per run. The Java probe uses the merged MCP bearer credential capability for an HTTPS application call. Production cloud identity, MCP protocol behavior and transport mTLS are independent follow-up decisions. [Issuer and upstream](identity.py) · [Java credential probe](WorkloadCredentialProbe.java)

## Reference run

Against ShenYu master `ea93a352d29f`, the selected Divide reactor suite ran 21 tests with no failures or skips. All 13 routing scenarios passed on the pinned images. In the identity experiment the kubelet rotated the 600-second projection in the same Pod after 533 seconds. The replacement obtained a credential. An already-issued credential returned HTTP 200 immediately after ServiceAccount deletion and was rejected 3.8 seconds later. In a separate replay, the same transition ended in HTTP 403 after 3.9 seconds. A new exchange could still succeed during Kubernetes invalidation propagation. Once TokenReview observed deletion, new exchanges returned HTTP 403. The example provider’s four-second limit applies to each issued credential. Rotation and invalidation timing vary across runs. [Bound service-account tokens](https://kubernetes.io/docs/reference/access-authn-authz/service-accounts-admin/#bound-service-account-tokens)

## Clean up

```sh
kind delete cluster --name "$CLUSTER" --kubeconfig "$KCFG"
rm -r -- "$RUN"
```

The temporary directory contains the experiment kubeconfig, image archives and compiled adapters. The optional local Docker tags can be removed with `docker image rm shenyu-8074-python:fixture shenyu-8074-java:fixture`.
