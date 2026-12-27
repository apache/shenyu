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

# Developer routing profiles for Divide

One user-service selector serves Alice, Bob and the shared deployment. It uses the
same rules, matching caches, discovery mechanism and load-balancing algorithm for
all three. A separate order-service selector continues to use its ordinary pool.
The opt-in applies to the namespace's Divide plugin.

## Run the example

Use JDK 17 and Python 3. From the repository root, build the two processes used in
the example, extract Admin, then run the script. Choose a new output directory.

```sh
VERSION=$(./mvnw -q -N -DforceStdout help:evaluate -Dexpression=project.version)
./mvnw -B -Pminimal-http,release -pl shenyu-bootstrap-http,shenyu-dist/shenyu-admin-dist -am package \
  -DskipTests -Dmaven.javadoc.skip=true -Djacoco.skip=true
ADMIN="shenyu-dist/shenyu-admin-dist/target/apache-shenyu-${VERSION}-admin-bin"
HTTP="shenyu-bootstrap-http/target/apache-shenyu-http-${VERSION}-bin/apache-shenyu-http"
tar -xzf "${ADMIN}.tar.gz" -C shenyu-dist/shenyu-admin-dist/target
python3 shenyu-examples/divide-developer-profiles/demo.py \
  --admin "$ADMIN" --gateway "$HTTP" --output /tmp/shenyu-profile-demo
```

The script starts an in-memory H2 Admin, a gateway connected to its WebSocket
listener and four HTTP servers on loopback. An example-only WebFlux filter verifies
random bearer tokens and installs the corresponding principal. The script alternates
identities at one cached URI and checks the recipients' responses. It also tries a
guest account and anonymous traffic, changes instance readiness and labels, removes
and restarts a personal service, switches the fallback mode and restores the original
configuration. All spawned services stop when the example exits. The output directory
contains Admin and gateway logs. To exercise Spring WebClient, repeat with
`--client webClient` and a fresh output directory.

## Configure an existing namespace

1. Use your gateway's authentication integration to establish
   `ServerWebExchange.getPrincipal()`. Match the configured principal name exactly.
   The personal discovery label can be an alias. Raw request headers, query parameters
   and the request address do not grant a profile. A gateway that supplies no
   authenticated principals serves the shared pool on enrolled selectors.
2. Identify the existing Divide selector for each service. The example uses
   `POST /shenyu-client/register-metadata` and `POST /shenyu-client/register-uri`
   to create ordinary service routes and LOCAL discovery entries. Inspect
   `GET /selector/{selectorId}` for the discovery handler and registered upstreams.
   Add a `labels` object to each member's existing `props`, which is a JSON string.
   For example, the shared member's decoded properties contain
   `{"labels":{"dev":"shared"}}`. Update a single member with
   `POST /discovery-upstream`, preserving its ID, handler, namespace, address,
   protocol, status, weight and other properties. `PUT /discovery-upstream/{discoveryHandlerId}`
   replaces the **entire** member list.
3. With an authenticated Admin session, query
   `GET /namespace-plugin?namespaceId={namespaceId}&name=divide&currentPage=1&pageSize=10`.
   Get the selected relation with `GET /namespace-plugin/{id}`. Merge the block below
   into the relation's existing decoded `config`, replacing `user-selector-id`
   with the actual ID. Send `PUT /namespace-plugin/{id}` with the original
   `namespaceId`, `pluginId`, `name`, `sort`, `enabled` and the resulting
   `config` serialized as a JSON **string**. The example performs these operations
   using an Admin token in `X-Access-Token`.

```json
{
  "developerProfiles": {
    "selectors": {
      "user-selector-id": {"labelKey": "dev", "sharedValue": "shared", "fallback": "strict"}
    },
    "principals": {
      "alice@example.test": {"labelValue": "red", "selectors": ["user-selector-id"]},
      "bob@example.test": {"labelValue": "blue", "selectors": ["user-selector-id"]}
    }
  }
}
```

A configured principal overrides only its listed selectors. On an enrolled selector,
unmapped or anonymous callers and principals without that override get only the
explicitly labelled shared instances. Unenrolled selectors retain ordinary Divide
behavior. Personal aliases must be unique within one selector and distinct from the
shared value. Enabled canary configuration and developer profiles cannot be combined
on one selector. This allows canary rules to continue on other selectors.

## Unavailable instances and diagnostics

| Situation on an enrolled selector | Initial decision |
| --- | --- |
| An admissible personal member exists | Balance inside that personal pool |
| No admissible personal member, `strict` | Return HTTP 503 |
| No admissible personal member, `shared` | Try the explicitly labelled shared pool |
| The selected shared pool is empty or unavailable | Return HTTP 503 |

A draining, not-ready, removed or relabelled member stops qualifying when its
discovery update is applied. Breaker admission, half-open probes and affinity operate
inside the resolved pool. Once a request dispatches to a personal pool, retry and
failover stay in that pool and consult current membership. An address reassigned to
another label is ineligible even for a retry to the same host. Divide handles
retries for these requests. Transport-level automatic retries and redirect following
are disabled for profiled traffic.

Enable DEBUG for `org.apache.shenyu.plugin.divide.DivideProfileRoutes` to see
the selector and a bounded decision reason. The same reason is available to gateway
code via `DividePlugin.PROFILE_REASON` on the exchange.

| Reason | Meaning |
| --- | --- |
| `personal_match` | A personal candidate was admitted |
| `shared_selection` | The caller has no override for this service |
| `shared_fallback` | The personal pool was unavailable before dispatch |
| `strict_miss` | Strict mode found no admissible personal member |
| `shared_miss` | No admissible shared member exists |
| `invalid_configuration` | Required scoped data is missing, invalid or conflicts with canary |

## Rollout and rollback

Upgrade Admin and every gateway that will serve the namespace. Initially register
only shared service instances and give them their shared label. Enable the profile
and wait for each serving gateway to finish syncing. With strict mode and only
shared members present, verify a personal request gets 503 and a shared request
reaches the shared endpoint on each gateway. Then register personal instances.
Older gateways ignore the new configuration. Keep new or restarted gateways out
of service until their initial configuration and discovery snapshots are ready.

To roll back, remove or drain personal instances first. Confirm each serving gateway
has applied that discovery change, then remove only `developerProfiles` from the
namespace relation and PUT the configuration again. Ordinary Divide selection resumes
and can use unlabelled instances. The discovery and plugin updates travel separately,
so their order matters during rollout and rollback.
