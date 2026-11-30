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

# Register an HTTP service with ShenYu

The Python example registers one Divide route, announces its backend address, renews the instance heartbeat and withdraws the address. It uses the Python standard library. Implementers in other languages can start with the [v1 OpenAPI description](../../shenyu-register-center/shenyu-register-protocol/src/main/resources/registration/v1/openapi.yaml), [serialized messages](../../shenyu-register-center/shenyu-register-protocol/src/main/resources/registration/v1) and [endpoint and lifecycle contract](../../shenyu-register-center/shenyu-register-protocol/README.md).

## Run the interoperability checks

Use Bash on Linux or macOS, JDK 17 with `JAVA_HOME` set, Python 3.9 or later, and curl. Run the blocks in the same shell from the repository root. Use free local ports 18995 and 19195, or set `ADMIN_PORT` and `GATEWAY_PORT` before running. The setup starts a disposable in-memory H2 Admin in MySQL compatibility mode and the full Bootstrap with WebSocket synchronization.

```bash
set -e
root="$PWD"
run_dir="$(mktemp -d "${TMPDIR:-/tmp}/shenyu-registration.XXXXXX")"
export ADMIN_PORT="${ADMIN_PORT:-18995}" GATEWAY_PORT="${GATEWAY_PORT:-19195}"
admin="http://127.0.0.1:$ADMIN_PORT"
gateway="http://127.0.0.1:$GATEWAY_PORT"
namespace=649330b6-c2d7-4edc-be8e-8a54df9eb385
export SHENYU_SYNC_WEBSOCKET_TOKEN="$(python3 -c 'import secrets; print(secrets.token_hex(32))')"
java17="$JAVA_HOME/bin/java"

./mvnw -B -ntp -pl shenyu-admin,shenyu-bootstrap,:shenyu-spring-boot-starter-client-springmvc -am install \
  -DskipTests -Dmaven.javadoc.skip=true -Drat.skip=true -Djacoco.skip=true
./mvnw -B -ntp -f shenyu-examples/shenyu-examples-http/pom.xml clean package -DskipTests
for module in shenyu-admin shenyu-bootstrap; do
  ./mvnw -B -ntp -pl "$module" org.apache.maven.plugins:maven-dependency-plugin:3.6.1:build-classpath \
    -DincludeScope=runtime "-Dmdep.outputFile=$run_dir/$module.cp"
done
```

```bash
pids=()
stop_registration_services() {
  for pid in "${pids[@]}"; do kill "$pid" 2>/dev/null || true; done
  for pid in "${pids[@]}"; do wait "$pid" 2>/dev/null || true; done
  pids=()
}
trap stop_registration_services EXIT
start_service() {
  local module="$1" main="$2"
  shift 2
  (cd "$run_dir" && exec "$java17" -Xms768m -Xmx1024m -XX:ActiveProcessorCount=4 -Dio.netty.eventLoopThreads=4 \
    -cp "$root/$module/target/$module.jar:$(cat "$run_dir/$module.cp")" "$main" \
    --server.address=127.0.0.1 --logging.level.org.apache.shenyu.register.common.utils.RegisterUtils=WARN "$@") \
    >"$run_dir/$module.log" 2>&1 &
  pids+=("$!")
}
wait_ready() {
  for ((i=0; i<120; i++)); do
    if curl -fsS --noproxy '*' --max-time 2 "$1/actuator/health" >/dev/null 2>&1; then return 0; fi
    sleep 1
  done
  echo "Startup timed out. Inspect $run_dir" >&2
  return 1
}
SPRING_APPLICATION_JSON="$(python3 -c 'import json,secrets; print(json.dumps({"shenyu":{"jwt":{"secret-key":secrets.token_hex(32)}}}))')" \
  start_service shenyu-admin org.apache.shenyu.admin.ShenyuAdminBootstrap \
    "--server.port=$ADMIN_PORT" --spring.profiles.active=h2 \
    '--spring.datasource.url=jdbc:h2:mem:registration;DB_CLOSE_DELAY=-1;MODE=MySQL;' \
    "--shenyu.sync.websocket.allowOrigins=ws://127.0.0.1:$GATEWAY_PORT" --shenyu.register.props.checked=false
wait_ready "$admin"
start_service shenyu-bootstrap org.apache.shenyu.bootstrap.ShenyuBootstrapApplication \
  "--server.port=$GATEWAY_PORT" "--shenyu.sync.websocket.urls=ws://127.0.0.1:$ADMIN_PORT/websocket" \
  "--shenyu.sync.websocket.allowOrigin=ws://127.0.0.1:$GATEWAY_PORT" "--shenyu.heartbeat.serverLists=$admin"
wait_ready "$gateway"
```

For this disposable H2 fixture, read the seeded test login from the bundled Java example. With a separately provisioned test Admin, supply the corresponding values through the same environment variables. The verifiers use them on the operator side to inspect persisted state.

```bash
sample=shenyu-examples/shenyu-examples-http/src/main/resources/application.yml
export SHENYU_REGISTRATION_USERNAME="$(sed -n 's/^      username: //p' "$sample" | head -1)"
export SHENYU_REGISTRATION_PASSWORD="$(sed -n 's/^      password: //p' "$sample" | head -1)"
args=(--admin "$admin" --gateway "$gateway" --namespace "$namespace")
python3 -B script/registration-interop/verify-java.py "${args[@]}" \
  --producer-jar shenyu-examples/shenyu-examples-http/target/shenyu-examples-http.jar
python3 -B script/registration-interop/verify-python.py "${args[@]}"
```

Each command uses a fresh service identity and prints a JSON result. The Java verifier starts the official Spring MVC producer and lets its scheduler renew the heartbeat. The Python verifier starts a live HTTP backend, two independent registration listeners, and the Python CLI. It checks repeated registration, concurrent retries, a real gateway call and the upstream disappearing after `offline` while the backend still serves direct traffic. The Admin and gateway remain available for the example below. Run `stop_registration_services` when finished. Logs are in `$run_dir`.

## Give one service a registration credential

The operator creates a service binding covering one namespace, service name, context, list of public paths and upstream host/port. The listener handles only HTTP metadata, URI registration/heartbeat and offline. It reconstructs the permitted registration fields before forwarding to Admin. Give the business process its listener URL and service bearer. Keep Admin credentials on the operator side and restrict direct Admin network access to trusted clients. Across machines, configure `tlsCert` and `tlsKey` for the listener, use HTTPS to Admin, and trust the issuing CA. The example accepts cleartext HTTP on loopback.

The following local example uses ports 18189 and 18082. It serves a text file so that a gateway call can be compared with the upstream response.

```bash
mkdir -p "$run_dir/content/orders"
printf 'hello from orders\n' >"$run_dir/content/hello"
cp "$run_dir/content/hello" "$run_dir/content/orders/hello"
python3 -m http.server 18189 --bind 127.0.0.1 --directory "$run_dir/content" >"$run_dir/orders.log" 2>&1 &
pids+=("$!")
export SHENYU_REGISTRATION_TOKEN="$(python3 -c 'import secrets; print(secrets.token_urlsafe(48))')"
python3 - "$run_dir/relay.json" "$admin" "$namespace" <<'PY'
import json, sys, time
from pathlib import Path
file, admin, namespace = sys.argv[1:]
binding = dict(tokenEnv="SHENYU_REGISTRATION_TOKEN", expiresAt=int(time.time()) + 600,
               namespaceId=namespace, appName="orders", contextPath="/orders",
               host="127.0.0.1", port=18189, paths=["/orders/hello"])
Path(file).write_text(json.dumps(dict(listenHost="127.0.0.1", listenPort=18082, adminUrl=admin,
    adminUsernameEnv="SHENYU_REGISTRATION_USERNAME", adminPasswordEnv="SHENYU_REGISTRATION_PASSWORD",
    bindings=[binding])))
PY
example=shenyu-examples/registration-http
python3 -Bu "$example/scoped_relay.py" --config "$run_dir/relay.json" >"$run_dir/relay.log" 2>&1 &
pids+=("$!")
for ((i=0; i<50; i++)); do grep -q '^LISTEN ' "$run_dir/relay.log" && break; sleep 0.1; done
grep -q '^LISTEN ' "$run_dir/relay.log"
business=(env -i "PATH=$PATH" "SHENYU_REGISTRATION_TOKEN=$SHENYU_REGISTRATION_TOKEN"
  python3 -B "$example/registration_client.py")
binding=(--url http://127.0.0.1:18082 --service orders --namespace "$namespace"
  --context /orders --path /orders/hello --host 127.0.0.1 --port 18189)
"${business[@]}" register "${binding[@]}"
for ((i=0; i<60; i++)); do
  reply="$(curl --noproxy '*' -fsS "$gateway/orders/hello" || true)"
  if [[ "$reply" == "hello from orders" ]]; then break; fi
  sleep 1
done
[[ "$reply" == "hello from orders" ]]
echo "$reply"
"${business[@]}" heartbeat "${binding[@]}"
"${business[@]}" offline "${binding[@]}"
```

`expiresAt` is a Unix timestamp in seconds. On a missing, expired or revoked service bearer, the business process must obtain a replacement from its operator. To rotate with overlap, provision a new bearer in a second binding for the same identity and permitted paths. Restart the listener with the new configuration, distribute the new bearer, then remove the old binding and restart. Update all listener replicas. Revoking a bearer stops subsequent registration requests on updated listeners. Withdrawing an already registered endpoint also requires an authorized offline or administrative action. The listener can renew its own Admin session once after HTTP 401.

## Interpret the result

| Observation | What it establishes |
| --- | --- |
| Registration returns HTTP 200 with the unquoted body `success` | Admin accepted the event for asynchronous processing. The listener returns success only after the Admin call acknowledges it. |
| The operator sees the Divide selector, rule, upstream and instance heartbeat in Admin | The change reached the corresponding Admin state. Repeating the same service identity, route and address should converge for sequential retries in this profile. |
| The expected business response arrives through a specific gateway | That gateway has observed sufficient configuration to route the request. Check the affected gateway and the response body again after offline. |

The client sends `X-Shenyu-Register-Protocol-Version: 1`. A missing header selects legacy v1. An unsupported, empty or repeated version is rejected. Fix the protocol choice before retrying. The listener publishes only its three registration capabilities. Broader Admin capability headers describe Admin endpoints, including a separate gateway-instance heartbeat.

A connection loss while sending metadata, URI registration or offline leaves delivery uncertain. Log the identity and operation, observe Admin and gateway state, and retry the same identity only when it is still the intended state. Register sends two requests, so metadata can precede an absent URI. Legacy heartbeats do not establish a boot generation. Old and new processes at the same address can race, including a late offline from the old process. The convergence check above does not guarantee exactly-once delivery, deduplication for every side effect or ordering across processes. Deployments using boot-session ownership must select Admin's separately configured fencing capability and follow its startup/generation protocol. The reference listener implements the legacy lifecycle only. [Fencing and admin wire schemas](../../shenyu-register-center/shenyu-register-protocol/src/main/resources/registration/v1/openapi.yaml)

## Observed run

The server and Java example ran from the [ShenYu source baseline ea93a352d29f](https://github.com/apache/shenyu/commit/ea93a352d29fd217618ec431455c513c1b7ea515) with this change's Python example and verifiers, Temurin 17.0.21+9 and CPython 3.9.6 on macOS arm64. The native Java producer sent authenticated REGISTER, two scheduled HEARTBEAT messages and OFFLINE. All four returned HTTP 200 with `success` and protocol version 1.

| | Java producer | Python business client |
| --- | --- | --- |
| Actual gateway response | HTTP 200, `{"userId":"833eb59ec90741e7b662a02c7ace0a50","userName":"hello world"}` | HTTP 200, `{"service":"reg-python-2da8739fe5","result":"hello from Python"}` |
| Admin heartbeat time advanced (epoch ms) | 1796044214836 → 1796044224648 | 1796044272219 → 1796044281023 |
| Retries | Regular producer lifecycle exercised | Four acknowledged registrations, including two concurrent retries through separate listeners. The observed selector, rule and upstream remained unique. |
| After offline | Empty upstream list and HTTP 200 with ShenYu code `-119` | Same gateway result while the direct backend still returned HTTP 200 |
