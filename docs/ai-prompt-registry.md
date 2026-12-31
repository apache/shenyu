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

# Publishing a tenant prompt with aiPrompt

A release binds a logical prompt ID to an immutable version in one namespace and tenant. This example uses namespace `edge`, tenant `helpdesk` and prompt `support`. The Admin API owns versions and release history. A gateway receives the complete namespace release through configuration sync and selects a version when it admits a request.

## Set up the tenant and its evaluator

Enable `aiPrompt` in the namespace and install the aiPrompt starter on each gateway serving the rule. Configure authentication so WebFlux supplies the caller's verified `Principal` before the rule executes. The gateway resolves its tenant from the deployment mapping. For example:

```yaml
shenyu:
  prompt-registry:
    principals:
      edge:
        alice: helpdesk
        bob: helpdesk
```

In Admin, grant the relevant users namespace access and the required `plugin:aiPromptRegistry:read`, `edit`, `evaluate` or `publish` action (each uses the same `plugin:aiPromptRegistry:` prefix). Use the actual Admin user IDs in the tenant grants. Keep the Ed25519 private key in the operator's evaluation runner. Admin needs the Base64-encoded DER SubjectPublicKeyInfo public key only. To generate a local fixture key:

```sh
umask 077
openssl genpkey -algorithm ED25519 -out evaluator.pem
openssl pkey -in evaluator.pem -pubout -outform DER | openssl base64 -A
```

The following Admin configuration illustrates a small-traffic rollout. The model configuration digest identifies the exact operator-controlled model configuration evaluated by the runner. Replace the thresholds, windows, user IDs, model config digest and public key with deployment values.

```yaml
shenyu:
  prompt-registry:
    namespaces:
      edge:
        helpdesk:
          editors: [editor-id]
          publishers: [publisher-id]
          evaluators: [evaluator-id]
          inventory:
            compatible-models: [support-model]
            model-config-digest: "${SUPPORT_MODEL_CONFIG_SHA256}"
            dependencies:
              "[eval_set_version]": [support-eval-3]
              "[safety_policy_version]": [support-safety-2]
          evaluation:
            policy-version: gate-1
            public-key: "${SUPPORT_EVALUATOR_PUBLIC_KEY}"
            max-canary-basis-points: 500
            thresholds:
              min-quality-bps: 9500
              min-safety-bps: 9900
              max-latency-millis: 900
              max-cost-micros: 2500
            window:
              min-samples: 200
              min-offline-window-millis: 60000
              min-canary-window-millis: 600000
              max-evidence-age-millis: 86400000
```

### Roll out the registry in a WebSocket namespace

1. Leave the namespace out of Admin's `shenyu.prompt-registry.namespaces` while upgrading its gateways. During this stage, authenticated older gateways can still receive ordinary configuration updates. Upgrade every gateway that can receive traffic for the namespace, configure its renderer and principal mapping, and verify that it reconnects and completes its initial configuration sync.
2. Enable the namespace on every Admin replica with the same tenant policy and evaluation trust. Finish restarting the replicas and check that the serving gateways reconnect successfully. An enrolled namespace rejects handshakes from gateways that lack the registry capability, including reconnects.
3. Publish the first evaluated release, then bind the route to its alias. Publication, canary and promotion check the sessions on the Admin replica handling the operation. Check the serving fleet across all replicas before binding a route.

An older gateway can forward a request without applying its bound prompt. A gateway can keep serving cached routes after Admin rejects its configuration connection. If a namespace already has bound routes, drain any older gateway from business traffic and wait for in-flight requests to finish before upgrading it. Return it to service after the upgraded gateway has synchronized the namespace configuration and a request to the bound route uses the expected release.

A non-WebSocket sync channel cannot report its fleet version through a WebSocket handshake. After verifying that every gateway consuming that namespace runs the renderer and has its authenticated principal mapping, the deployment operator can confirm that namespace in Admin:

```yaml
shenyu:
  prompt-registry:
    confirmed-non-websocket-namespaces: [edge]
```

This list defaults to empty. Any active non-WebSocket channel requires the confirmation, including in a mixed-channel deployment. A connected incompatible WebSocket gateway still prevents release. Withdraw active rules and releases before downgrading gateways, then remove the confirmation from Admin.

Ordinary WebSocket synchronization keeps the committed release when another gateway lacks the capability. The gateway skips disabled plugins. Drain traffic from bound routes before disabling aiPrompt if those routes must always apply a prompt. Re-enabling the plugin restores the same committed release without a new publication. If a non-WebSocket transport loses operator confirmation, Admin omits the manifests until confirmation is restored. A full configuration refresh then restores the committed release. Explicit withdrawals and deletions still prevent a delayed update from reviving a release.

Deleting the namespace's aiPrompt plugin removes its release from the gateway. Reattaching the plugin at the same generation leaves bound requests at HTTP 503. To restore service, a publisher can use `ROLLBACK` with a new operation ID, the alias's last release generation, a previously published version and a valid offline receipt. Admin checks the current policy and issues a new namespace generation. Verify the expected version on a bound request before restoring traffic.

## Freeze a candidate

Use an authenticated Admin token through `X-Access-Token`. All paths below are relative to `/prompt-registry/edge/helpdesk/support`. In `draft.json` below, substitute the actual SHA-256 value for `MODEL_CONFIG_SHA256`. Preserve `${locale}` as literal template text.

```json
{
  "generation": 0,
  "definition": {
    "systemPrompt": "Answer the support question in ${locale}.",
    "templateVariables": {"locale": {"type": "string", "limit": 32}},
    "target": {
      "taskType": "support",
      "modelFamily": "support-family",
      "modelConfigDigest": "MODEL_CONFIG_SHA256",
      "compatibleModels": ["support-model"],
      "dependencies": {
        "tool_schema_version": "unused",
        "retriever_version": "unused",
        "index_version": "unused",
        "safety_policy_version": "support-safety-2",
        "eval_set_version": "support-eval-3"
      }
    }
  }
}
```

Send `PUT /draft` with this body. The first save returns draft generation 1. Send `POST /versions` with `{"version":"v1","draftGeneration":1,"reason":"First reviewed support template"}`. Save the returned `data.identity` and `data.digest` for the evaluation runner. A draft may be edited again using its current generation. A frozen version retains its own definition, dependency pins, owner, creation actor and digest.

## Sign an evaluation receipt

Run the independent evaluator against this manifest, evaluation set and model configuration. The following is the input shape for the signing example. Populate the actual identity, digest, model configuration, measured interval and measurements from that run. Timestamps are Unix epoch milliseconds. Quality and safety use basis points. The signer must use its own trusted measurements.

```json
{
  "binding": {
    "identity": {"namespaceId":"edge","tenant":"helpdesk","promptId":"support","promptVersion":"v1"},
    "digest":"MANIFEST_SHA256", "evalSetVersion":"support-eval-3",
    "modelConfigDigest":"MODEL_CONFIG_SHA256", "policyVersion":"gate-1"
  },
  "window": {"stage":"offline","generation":0,"startMillis":0,"endMillis":0},
  "measures": {"samples":0,"qualityBps":0,"safetyBps":0,"latencyMillis":0,"costMicros":0}
}
```

For a local evaluator using Node.js, save this as `sign-receipt.cjs`. It signs the same ordered UTF-8 fields as `PromptEvaluation.signedBytes()` and writes the API payload to standard output. Use integer measurements and timestamps within JavaScript's safe-integer range.

```js
const fs = require('node:fs');
const {sign} = require('node:crypto');
const [keyFile, evidenceFile] = process.argv.slice(2);
const evidence = JSON.parse(fs.readFileSync(evidenceFile, 'utf8'));
const {binding: b, window: w, measures: m} = evidence;
const id = b.identity;
const fields = [
  'shenyu-prompt-evidence-v1',
  [id.namespaceId, id.tenant, id.promptId, id.promptVersion],
  [b.digest, b.evalSetVersion, b.modelConfigDigest, b.policyVersion],
  [w.stage, w.generation, w.startMillis, w.endMillis],
  [m.samples, m.qualityBps, m.safetyBps, m.latencyMillis, m.costMicros]
];
const bytes = Buffer.from(JSON.stringify(fields), 'utf8');
evidence.signature = sign(null, bytes, fs.readFileSync(keyFile)).toString('base64');
process.stdout.write(JSON.stringify(evidence));
```

Run `node sign-receipt.cjs evaluator.pem measured.json > signed.json` and submit `signed.json` to `POST /receipts` as the evaluator. Keep the receipt ID from `data`. Admin independently checks the scope, signature, digest, model configuration, evaluation policy, sampling window and thresholds.

## Publish, canary and roll back

Send release commands to `POST /releases` as the publisher. Use fresh UUIDs for distinct operations. Retrying an identical command with its original UUID returns the recorded outcome for that actor. For example, a first publication uses this shape:

```json
{
  "action": "PUBLISH", "expectedGeneration": 0,
  "operationId": "cdd45fcb-ca6a-49ca-969e-05deba139e8d", "reason": "Publish reviewed support v1",
  "target": {"version":"v1","offlineReceipt":"V1_OFFLINE_RECEIPT","onlineReceipt":null,"basisPoints":0}
}
```

| Operation | Input and observable result |
| --- | --- |
| Bind and serve | Set the matching `aiPrompt` rule handle to `{"registryAlias":"support"}`. A verified `alice` request with `"shenyu_prompt_variables":{"locale":"English"}` gets the v1 system prompt. Typed variables are consumed during rendering. |
| Prepare v2 | Update the draft with the current draft generation, freeze `v2` using the new draft generation and obtain a fresh offline receipt for v2. |
| `CANARY` | Send the last release generation as `expectedGeneration`, version `v2`, its offline receipt, and `basisPoints: 500`. The same authenticated subject gets a stable assignment within the tenant. Newly admitted requests see the rollout once their gateway receives it. |
| Evaluate online | Obtain the canary's `generation` and `startedAt` from `GET /release/current`. Measure an interval beginning at or after its start. The online receipt must name that generation and v2, and satisfy the policy's delay, sample size, age and thresholds. |
| `PROMOTE` | Send v2, both valid v2 receipts, the expected canary generation and `basisPoints: 0`. On success v2 becomes stable. Requests already admitted keep their prior version through streaming, retries and fallback. |
| `ROLLBACK` | Send the last release generation, previously published `v1` and a currently valid offline receipt for v1. Admin rechecks authorization, model compatibility and dependency pins. The saved version and prior release history stay intact. |
| `WITHDRAW` | Send the current generation and a `target` object with `basisPoints: 0`. A bound alias with no active release cannot serve new requests. A publisher can restore a still-authorized historical version via `ROLLBACK`. |

Use the generation returned by **that alias's** previous transition. It need not be the previous integer because a namespace snapshot can contain multiple aliases. After a concurrent-write conflict, reload the alias state before retrying. Read individual records with `GET /version/v2`, `GET /history/{generation}` and `GET /tip/current`.

Bind the alias to an AI route that runs aiPrompt first and forwards through AiProxy. aiPrompt pins the selected manifest for the request. AiProxy checks the actual provider model for each attempt and owns cache authorization and terminal audit. Direct HTTP forwarding does not resolve the provider model in AiProxy. Terminal audit records the effective prompt ID/version. The [message compatibility matrix](ai-prompt-message-compatibility.md) covers Chat, Responses and tool payloads.

Exact and semantic caching both require an authorized cache scope for the tenant. For bound requests, both caches include the namespace, prompt ID, version and manifest digest in the cache identity. Two releases that render identical text still have separate entries. A request without a binding cannot reuse a bound response.
