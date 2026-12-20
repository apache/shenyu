# Instance state contract

The Admin API, instance charts, dashboard, and `instance_info.instance_state` use the same persisted codes:

| Code | API/chart name | Dashboard meaning |
| --- | --- | --- |
| `0` | `DELETED` | The instance exceeded the deletion timeout and is retained as an expired record. |
| `1` | `ONLINE` | A heartbeat was received within the liveness timeout. |
| `2` | `OFFLINE` | The liveness timeout elapsed, but the deletion timeout has not elapsed. |

`DELETED` describes a liveness state, not physical deletion of the database row. A subsequent accepted heartbeat allows the checker to return the instance to `ONLINE` using the existing identity.

Unrecognized numeric codes are displayed as `UNKNOWN`, rather than being relabeled as `DELETED`. Unknown is a presentation fallback, not a new stored code. The dashboard also uses that fallback for absent or malformed values; Admin continues its existing handling of legacy null states.

## Interpreting an online business instance

A service can keep sending heartbeats while its process accepts TCP connections and its HTTP readiness endpoint returns 503. The instance chart, active checks and request circuit breaker observe different parts of that example.

| Signal | Observer and scope | What the current implementation measures |
| --- | --- | --- |
| Registration heartbeat | Admin, for the registered instance | For an ordinary HTTP registration, an accepted heartbeat refreshes instance information. In central probe mode the heartbeat path also requests an active discovery status. In local probe mode it skips that status write. See [client registration](../shenyu-admin/src/main/java/org/apache/shenyu/admin/service/register/AbstractShenyuClientRegisterServiceImpl.java). |
| Declared admission | Client declaration, synchronized through Admin | A registered service can declare itself unready or draining. On a snapshot update the gateway removes those upstreams from both health pools. A successful socket check cannot admit an endpoint excluded by that declaration. See [gateway membership updates](../shenyu-loadbalancer/src/main/java/org/apache/shenyu/loadbalancer/cache/UpstreamCacheManager.java). |
| Central active check | Admin, shared through discovery and selector updates | With HTTP registration, checking enabled and central probe mode, the [Admin checker](../shenyu-admin/src/main/java/org/apache/shenyu/admin/service/impl/UpstreamCheckService.java) checks the registered address from the Admin network. A failure here can affect multiple gateways. |
| Local active check | Each gateway with upstream checking enabled | The [gateway checker](../shenyu-loadbalancer/src/main/java/org/apache/shenyu/loadbalancer/cache/UpstreamCheckTask.java) updates its own healthy upstream snapshot. Two gateways can observe different results for the same address. In local probe mode, enable gateway checking on each bootstrap as described in [Admin configuration](../shenyu-admin/src/main/resources/application.yml). |
| Forwarded request outcome | The Divide plugin and the HTTP client, within one gateway | The [upstream circuit breaker](../shenyu-plugin/shenyu-plugin-base/src/main/java/org/apache/shenyu/plugin/base/circuitbreaker/UpstreamCircuitBreaker.java) records outcomes for the selector and selected upstream. A half-open trial uses a forwarded call. This signal depends on request traffic. |

The default Admin and gateway connectivity checkers call [UpstreamCheckUtils.checkUrl](../shenyu-common/src/main/java/org/apache/shenyu/common/utils/UpstreamCheckUtils.java). Even with an `https://` address, the check opens and closes a TCP socket. It sends no TLS handshake or HTTP request. A listening port can therefore pass these checks while an application returns 503. Required business readiness, described below, adds a separate gateway-local observation. An operator investigating this case needs the application's readiness result from the affected gateway's network and the independently reported registration state.

## Compatibility

The backend has always defined code `0` as `DELETED`. Older dashboard versions called it “unknown”; schema comments repeated that label. The fix corrects those labels and leaves all stored numeric values and timeout transitions intact. Do not convert historical `0` records to a new code. Upgrade SQL updates only the column description, preserving the existing column type and constraint.

Deploy the coordinated dashboard build with this contract. Charts continue to expose the canonical state names above. No data rewrite or new state migration is required.

## Bundled dashboard provenance

The Admin static resources were generated from dashboard source commit `2ea489ba2865dd41629e4b99935b4a4cec8efe2a` (tree `4a0123984992a9de39458a35785069c8b5fd3f9e`), based on `apache/shenyu-dashboard@5a9e5ae0734fb3ca90b6287479af478dc7480797`. This is the dashboard baseline already shipped by ShenYu master `80559e842c5098ded24ded8390b5d361db0ef4e9` through [ShenYu #8280](https://github.com/apache/shenyu/pull/8280).

Only the instance-state changes from dashboard source companion [#727](https://github.com/apache/shenyu-dashboard/pull/727), commit `f239397e67c970c25a769f3b41ad3aaa7aca7a72`, are applied to that baseline. The source patch changes the English and Chinese state labels and instance renderer, with regression tests. It retains the shipped MCP initial state, removed API-document route, and policy time-formatting guards.

Build: Node.js `22.23.1`, npm `10.9.4`; `npm ci --offline --no-audit --no-fund`, then `NODE_OPTIONS=--openssl-legacy-provider npm run build`. The install uses the checked-in lockfile; no dependency or lockfile was changed.

Generated JavaScript: `index.d6934e98.js`; SHA-256 `9265d5fc61bfcd0dcafd0df4f74d39d68e041450af9bd92f37b13342d0b09b67`. The active JavaScript and HTML match the build output byte for byte. CSS, favicon, and both images are byte-identical to the previous master bundle; HTML changes only the JavaScript filename. Reversing only the four compiled state-label changes makes the JavaScript byte-identical to the previous `index.600a112f.js`.

Validation: all 54 dashboard test suites / 325 tests passed, full lint passed with existing warnings, and the production build passed. The five targeted backend test classes passed 86 tests with no failures, errors, or skips; the Maven reactor compiled successfully and passed Checkstyle. Native database upgrade scripts and a live Admin heartbeat/dashboard deployment were not run.

## Required business readiness on Divide

An operator can require a readiness check for a specific selector in that namespace's **Divide plugin configuration**. Upgrade Admin and every gateway serving the namespace before enabling it. Older gateways ignore the optional setting and continue legacy routing. A selector without a policy continues its existing behavior.

For example, if a registered service listens at the explicitly approved literal address and advertises the following JSON field in a URI registration, ShenYu can test the service from each gateway.

~~~json
{"readinessProbe":{"type":"HTTP","method":"GET","path":"/ready","expectedStatus":"200"}}
~~~

The new policy uses strict JSON and can coexist with the existing multi-selector and multi-rule settings. Legacy configuration without the readiness field, including the unquoted field names emitted by the Kubernetes controllers, remains supported.

~~~json
{
  "readinessProbes": [{
    "selectorId": "orders-selector",
    "targets": ["192.0.2.10:8080"],
    "probe": {"type":"HTTP","method":"GET","path":"/ready","expectedStatus":"200"},
    "timeoutMillis": 500,
    "intervalMillis": 5000,
    "failureThreshold": 2,
    "successThreshold": 2,
    "concurrency": 1,
    "maxBackoffMillis": 30000,
    "freshnessMillis": 15000
  }]
}
~~~

The HTTP descriptor selects GET or HEAD, one origin-relative path and one expected 2xx code. Every field value in the client declaration is a string. Use an absolute path of at most 200 characters, with segments containing ASCII letters, digits, underscores or hyphens. The empty/root path is written as `/`. Query strings, fragments, alternate authorities and headers are rejected. TCP uses `{"type":"TCP"}` and only checks connection establishment. HTTP application probes require a plaintext HTTP upstream. On an HTTPS upstream an explicitly configured TCP probe checks connectivity only. The gateway opens a direct connection to the approved literal IP and registered port. Redirects fail, hostnames are never resolved, and wildcard, multicast and link-local addresses cannot be authorized. The probe sends no credentials. An authenticated health route, including a credential reference, is unsupported and cannot cause a fallback. If a service requires authentication, leave its existing routing policy in place or provide a dedicated non-secret readiness route restricted to the gateways at the network level.

| Operator setting | Default | Accepted range |
| --- | --- | --- |
| `intervalMillis` | 5,000 | 1,000–60,000 |
| `timeoutMillis` | 1,000 | 100–5,000, at most the interval |
| `failureThreshold`, `successThreshold` | 2 each | 1–10 |
| `concurrency` | 1 per selector | 1–4, with an additional limit of 8 concurrent checks per gateway |
| `maxBackoffMillis` | Greater of 30,000 and the interval | Interval through 300,000 |
| `freshnessMillis` | Greater of 15,000 and twice the interval | Up to 600,000. Minimum depends on `successThreshold`. |

With `successThreshold` set to 1, the minimum freshness is `intervalMillis`. For consecutive successes, freshness must exceed `intervalMillis + timeoutMillis + 100` to allow one scheduler tick and the next probe to finish before the previous result expires. For example, an interval of 1,000 ms and a timeout of 200 ms require at least 1,301 ms. If scheduling is delayed beyond the freshness window, the gateway still excludes the member until fresh results meet the threshold.

A Divide config can require up to 16 selectors with up to 16 exact target addresses per selector. Upstreams outside that selector's allowlist or lacking the matching declaration remain ineligible. The HTTP check consumes only the response headers within a bounded deadline. Repeated failures double the delay up to the configured ceiling. Saturation leaves work due for a later scheduling turn. A successful result resets the delay. Deadlines use a monotonic clock.

| Inputs at this gateway | Eligibility of a new Divide selection |
| --- | --- |
| No readiness policy applies | Use existing membership, healthy pool, gray/canary and breaker rules. |
| Discovery removed or marked the member offline, or the member is draining or unready | Excluded, including after a late success. The current discovery provider owns membership. |
| Required policy has no matching declared capability, or the local result is unknown or stale | Excluded, including on a cold gateway. |
| Fresh, matching local checks have met the success threshold | Eligible if ordinary healthy-pool, rule partition and passive breaker checks also admit the member. |
| Fewer than the failure threshold after admission | Previously admitted while the last positive evidence remains fresh. |
| Failure threshold reached | Excluded until fresh consecutive successes meet the recovery threshold. |

Fresh registration can change or withdraw the capability. A heartbeat refresh or explicit READY/DRAINING transition does not replace it. An external discovery provider can supply the same capability through its upstream properties, for example `{"readinessProbe":"GET /ready 200"}`. A provider cannot add an authorized destination to the operator's list. Policy or membership replacement invalidates earlier evidence. Removal and re-addition require a fresh observation. A gateway never publishes its probe result to Admin or another gateway. In central mode an Admin failure may still remove a member globally. In local mode the Admin network cannot rule out an otherwise-live member on another gateway. Existing TCP checks can narrow the healthy pool independently. The request breaker owns passive failures and its exclusive half-open trial. A readiness check cannot clear it.
