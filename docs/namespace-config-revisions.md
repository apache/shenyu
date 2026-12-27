<!--
Licensed to the Apache Software Foundation (ASF) under one
or more contributor license agreements.  See the NOTICE file
distributed with this work for additional information
regarding copyright ownership.  The ASF licenses this file
to you under the Apache License, Version 2.0 (the
"License"); you may not use this file except in compliance
with the License.  You may obtain a copy of the License at

  http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing,
software distributed under the License is distributed on an
"AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
KIND, either express or implied.  See the License for the
specific language governing permissions and limitations
under the License.
-->

# Publish and assign namespace Rewrite revisions

A managed namespace stages Rewrite selectors, rules, conditions and rule handles together.
Normal dashboard saves update the draft. Publishing validates the entire draft and saves an immutable
revision. Assigning that revision switches new requests on the selected gateway. A request already
admitted to the gateway continues with its original view until it completes, fails or is cancelled.

## Prepare a namespace

Apply the database upgrade for your dialect before starting the upgraded Admin. Run the same upgraded
Admin version on every node using this database. Enable the Rewrite plugin and the WebSocket sync
starter on each participating gateway. Drain legacy gateways in the namespace before enrollment.
Enrollment suppresses ordinary Rewrite selector and rule sync for the whole namespace, including
legacy clients. Discovery endpoints, credentials and revocations, routing metadata, other legacy plugins, and
Rewrite's plugin-level enable switch continue to use their existing live update paths. A rollback
restores the scoped Rewrite configuration only.

Admin requires WebSocket to be the only configured gateway configuration transport. The example
below shows settings for a local installation. Use the deployment's authenticated WebSocket endpoint
and transport security in production. If several standalone Admin instances share a database, enable
reconciliation on **each** node so sessions also see assignments written through another node.

```yaml
# Admin application.yml
shenyu:
  sync:
    websocket:
      enabled: true
      token: ${SHENYU_SYNC_WEBSOCKET_TOKEN}
      allowOrigins: http://localhost:9195;http://localhost:9196;
      reconciliation:
        enabled: true
        interval: 60s
```

Give each independently assigned gateway a stable, case-sensitive target name in its own configuration.
Use the same token as Admin and an origin in its allowlist. Both local example gateways may use
the same allowed origin. For a second local instance set a distinct server port, metrics port and
target (for example, `green`). Replicas intentionally sharing a target receive the same assignment.
A target is a routing name inside the trusted sync connection; any peer with the shared sync
credential can declare it.

```yaml
# Gateway application.yml
server:
  port: 9195
shenyu:
  namespace: 649330b6-c2d7-4edc-be8e-8a54df9eb385
  sync:
    websocket:
      urls: ws://localhost:9095/websocket
      allowOrigin: http://localhost:9195
      token: ${SHENYU_SYNC_WEBSOCKET_TOKEN}
      revision-target: blue
```

A fresh gateway with a configured target returns HTTP 503 on gateway requests until it receives a
valid assignment. Plan the initial cutover with drained instances or bring the target into service
after assignment. A gateway already serving an assigned revision keeps its active view during
disconnects. On restart it requests the persisted assignment again. Leaving `revision-target`
unset preserves the existing gateway behavior in unmanaged namespaces.

## Publish, verify and roll back

The following shell commands use `curl`, `jq`, a dashboard session token, and the namespace in the
example above. Use an Admin account authorized to manage the complete set of Rewrite selectors and
rules in that namespace. Create or edit its selectors and rules using the ordinary dashboard forms.
The status response contains `enrolled` and the latest published revision. A target's assignment
and the gateway's observed behavior may lag the published head.

```sh
ADMIN=http://localhost:9095
NS=649330b6-c2d7-4edc-be8e-8a54df9eb385
API="$ADMIN/namespace-revision/$NS"
: "${SHENYU_ADMIN_TOKEN:?set a dashboard session token}"
revision_api() {
  curl --fail-with-body --silent --show-error -X "$1" -H "X-Access-Token: $SHENYU_ADMIN_TOKEN" "$API/$2" |
    jq -e 'if .code == 200 then .data else error(.message // .msg // "Admin request failed") end'
}
revision_api POST enroll
revision_api GET status
revision_api POST 'publish?baseRevision=0'
revision_api PUT 'targets/blue?baseRevision=0&revision=1'
revision_api PUT 'targets/green?baseRevision=0&revision=1'

# Save changes to both the Rewrite selector and its rule in the dashboard.
revision_api POST 'publish?baseRevision=1'
revision_api PUT 'targets/blue?baseRevision=1&revision=2'
# Green continues serving revision 1, including after a restart.

# Restore the content of revision 1 as a new publication and assign it to blue.
revision_api POST 'publish?baseRevision=2&restoreRevision=1'
revision_api PUT 'targets/blue?baseRevision=2&revision=3'
```

To see the switch using `shenyu-examples-http`, register the example with ShenYu, enable the
Rewrite plugin, and start the two gateways above. For revision 1 create a custom-flow selector
matching URI `/http/test/waf/deny`, with Continue enabled. Give it one rule matching URI
`/http/test/waf/**` and a handle with regex `/http/test/waf/.*`, replacement `/test/waf/pass`
and `rewriteMetaData` false. For revision 2 change the selector URI to `/http/test/waf/pass`
and the rule replacement to `/test/waf/deny`. After each save, publish or assignment, check both
routes on each gateway:

```sh
for port in 9195 9196; do
  for route in pass deny; do
    curl -sS -X POST -H 'Content-Type: application/json' -d '{}' \
      "http://localhost:$port/http/test/waf/$route" | jq -c '{code, msg}'
  done
done
```

At revision 1 both calls report `pass` (application code 200). Both draft saves and publication of
revision 2 keep those results. Once assigned revision 2, blue reports `deny` for both calls
(application code 403). Green continues reporting `pass` for both. Assigning the restored revision
to blue makes both calls report `pass` again.

Use the latest **publication** number as the base for a publish and the target's current
**assignment** number as the base for an assignment. Zero is the initial base. A stale base fails.
An exact assignment retry resends the same revision. Version 1 validates built-in condition
types and operators; the gateway also requires their matching implementations to be installed.
An empty published selector/rule set removes the managed Rewrite behavior. Each assigned message
contains a full snapshot; a target can skip intermediate publications. Digest, object validation
or resource-limit failures leave the gateway on its last good view. A reconnect, full sync or
periodic reconciliation replays the current assignment.

A publication can contain up to 4,096 selector, rule and condition rows in total and 1 MiB of encoded UTF-8
content. Admin retains the latest 16 publications plus any older revisions still assigned to a
target; it supports up to 64 target names per namespace. Each gateway retains at most eight active
or in-flight generations and prepares one candidate at a time. A rollback can use any retained
revision. Releasing slow requests or streams frees their historical views for retirement.
