# AI Proxy observability

This document records what the AI Proxy measures today, what it deliberately does
not measure, and how each published metric is defined. It follows the five-layer
contract in [issue #8055](https://github.com/apache/shenyu/issues/8055) and the
attempt-lifecycle mapping in
[issue #8125](https://github.com/apache/shenyu/issues/8125).

Two rules shape everything below.

- A value that was not observed stays absent. It is never reported as zero, and
  it is never reported as a success.
- A capability the AI Proxy does not have is named as unsupported. It is not
  approximated by a related measurement.

## Published metrics

| Metric | Type | Labels | Unit | Scope |
| --- | --- | --- | --- | --- |
| `shenyu_agent_requests_total` | counter | `traffic`, `outcome`, `reason` | requests | logical request |
| `shenyu_agent_request_latency_millis` | histogram | `traffic`, `outcome` | milliseconds | logical request |
| `shenyu_agent_requests_inflight` | gauge | `traffic` | requests | logical request |
| `shenyu_agent_ai_attempts_total` | counter | `kind`, `outcome` | attempts | upstream attempt |
| `shenyu_agent_ai_attempt_latency_millis` | histogram | `kind`, `outcome` | milliseconds | upstream attempt |
| `shenyu_agent_catalog_observations_total` | counter | `state` | observations | catalog lease |
| `shenyu_authentication_rejections_total` | counter | `source`, `reason` | rejections | authentication |

`traffic` is `llm` for AI traffic and `mcp` for MCP traffic. `outcome` and
`reason` are lower-cased bounded enum names. No label carries a request id, a
user id, a tenant id, a target, a model name, a revision or any request or
response content.

### Definitions

`shenyu_agent_requests_total` counts one terminal logical request, including a
request rejected before it was dispatched. `outcome` is the logical semantic
outcome: `success`, `tool_error`, `error`, `timeout`, `cancelled`, `rejected` or
`rate_limited`. `reason` classifies why the request ended.

`shenyu_agent_ai_attempts_total` counts one upstream attempt that actually ran.
`kind` is `primary`, `retry`, `fallback` or `repair`.

An attempt is not the same thing as an upstream request that was actually
sent, and the counter counts attempts rather than upstream requests.

The counter increments when the attempt **ends**, not when it is registered.
Two boundaries decide whether a request that never reached the upstream is
counted:

- **Refusals that are knowable before the attempt is registered.** The
  transport checks the method, the destination and the request size before the
  attempt is registered. A request refused there leaves neither a counter
  increment nor an attempt record, because it never started an attempt.
- **Refusals that only the upload can discover.** The streaming path checks the
  *declared* `Content-Length` before the attempt is registered, but the actual
  uploaded bytes are only counted while the body is written. An upload whose
  real size exceeds the limit while its declared length does not is therefore
  discovered after the attempt was registered, and it is counted as a failed
  attempt.

So the counter is a count of *attempts that were registered and then ended*,
which is neither a count of upstream requests actually made nor a count of
requests the gateway refused. Read the "Derived rates" section below for what
each ratio means over that population.

`shenyu_agent_request_latency_millis` measures the logical request, from the
subscription that started it to its terminal signal. It includes backoff and
any fallback, so it is not an upstream generation duration.

`shenyu_agent_ai_attempt_latency_millis` measures one upstream attempt, from
the moment the attempt started to the moment it finished. It excludes queueing
and backoff, which belong to the logical request.

## Reliability

`reason` on `shenyu_agent_requests_total` currently carries:

| Value | Meaning |
| --- | --- |
| `none` | The request ended without a classified reason. |
| `authentication` | The request ended with HTTP status `401`. |
| `authorization` | The request ended with HTTP status `403`. |
| `resource_limit` | The request ended with HTTP status `413` or `429`. |

`catalog_unavailable`, `protocol` and `other` belong to the MCP path
(`AgentMcpTerminalObservation`) and do not appear on AI traffic. The label set is
closed, so a reader never has to guess whether a value is possible.

`reason` is derived from the **HTTP status the gateway finally assigned to the
request**, not from the upstream status. The gateway's own rejections share
that status space: a request the gateway refused before it reached the
upstream, and given a `401` by the gateway's own key authentication, is
reported as `authentication` exactly like an upstream `401`. The label
therefore does not say **who** answered with that status.

The following distinctions are **not** yet made, and a reader must not infer
them:

- a gateway rejection and an upstream rejection that produced the same status
  are not separated by `reason` today;
- the stage a timeout happened in — connection acquisition, response headers,
  stream idle, total stream duration — is not carried by any metric;
- `429` is reported as `resource_limit` together with `413`, so a rate limit
  and a payload limit are not separated.

`outcome` on the attempt counter separates a transport failure from an upstream
status, but it does not separate every transport error from every upstream
`5xx`: an attempt that failed before the upstream answered and an attempt that
received a `5xx` are both reported as a failed attempt, and the counter does
not carry the status of a failed attempt.
logical success does not erase the failed attempt.

### Derived rates

`retry_rate` and `fallback_rate` are derived from the attempt counter:

```
retry_rate   = sum(shenyu_agent_ai_attempts_total{kind="retry"})   / sum(shenyu_agent_ai_attempts_total)
fallback_rate = sum(shenyu_agent_ai_attempts_total{kind="fallback"}) / sum(shenyu_agent_ai_attempts_total)
```

These are **attempt rates**. The share of logical requests that made at least
one retry or fallback is not published, because no metric carries a
"this request retried" label. A retry that was scheduled and then cancelled
during its backoff produced no attempt, so it does not appear in either
numerator; it is not counted as a separate metric either.

The attempt counter carries the labels `kind` and `outcome` only. It has no
provider label, so the metric cannot be attributed to a single provider, and
its `outcome` vocabulary contains outcomes that are not provider failures,
such as `cancelled`, which is reported when the client went away.

**The real provider availability cannot be computed from the metrics that
exist today.** A ratio over the attempt counter is an **attempt success
share**, not a provider availability:

```
attempt_success_share = sum(shenyu_agent_ai_attempts_total{outcome="success"})
                       / sum(shenyu_agent_ai_attempts_total)
```

Its denominator is every attempt that was registered and then ended. It
includes attempts that never reached a provider, and attempts that ended for a
reason that is not the provider's fault. Reading it as availability
overstates the failure rate, and comparing it across periods compares two
populations rather than two availability levels.

Compute the ratio from the **counter increments of the same time window**, not
from the cumulative counter values: the counters are monotonic, so a
difference between two samples of the same counter is the number of attempts
in that window, while a ratio of two cumulative values is only meaningful for
counters that started at the same time. **When the window contains no attempt,
report no data rather than a zero** — the ratio has no denominator, and a zero
would read as "every attempt failed".

### Unsupported capabilities

The AI Proxy has neither a circuit breaker nor admission control. The
following are therefore **unsupported**, and no metric approximates them:

| Metric | Status | Reason |
| --- | --- | --- |
| `circuit_breaker_open_count` | unsupported | The AI Proxy has no circuit breaker. The Sentinel, Resilience4j and Hystrix circuit breaker counters in the metrics plugin belong to those plugins and do not cover AI upstream calls. |
| Breaker state | unsupported | Same. |
| Breaker-rejected requests | unsupported | Same. |
| Enforced overload or quota rejection rate | unsupported | The AI Proxy has no admission control. `shenyu_authentication_rejections_total` counts authentication rejections only. |

A rate limit answered by the upstream is not unsupported: the logical request
carries the `rate_limited` outcome, and the attempt counter carries a failed
attempt with that outcome. What is unsupported is a **rejection rate for
locally enforced limits**, because the AI Proxy enforces none.

## Performance

| Requirement | Status |
| --- | --- |
| `e2e_latency`, split into gateway processing and client-perceived | partial: `shenyu_agent_request_latency_millis` measures the logical request; there is no separate client-visible boundary measurement |
| Upstream attempt duration separated from queue and backoff | supported: `shenyu_agent_ai_attempt_latency_millis` versus `shenyu_agent_request_latency_millis` |
| Application admission wait separated from connection acquisition | unsupported: the AI Proxy has no admission control |
| `TTFT` | unsupported: the first content boundary is not measured yet |
| `TPOT` | unsupported: a chunk or an SSE frame is not a token, and no metric estimates one |
| `streaming_interrupted_rate` | unsupported: there is no started-stream denominator |
| `queue_time` | unsupported: the AI Proxy has no admission queue |
| `retrieval_latency`, `rerank_latency`, `tool_latency` | unsupported: these stages are not part of the AI Proxy request path |

A stream that answered `200` and then failed is reported as a failed attempt
with an `error` or `timeout` outcome, but the distinction between a client
cancellation, a downstream stall, an upstream failure, a deadline expiry and a
protocol-incomplete stream is not carried by a metric.

Fleet percentiles are not averages of per-instance percentiles. The metrics
plugin exports histograms; aggregating them is the reader's job, and the
percentiles must be computed from the merged histogram buckets.

## Cost

| Metric | Status |
| --- | --- |
| `input_tokens`, `output_tokens` | supported through the usage records, not through the metrics plugin |
| Provider-reported, estimated, unknown and known-zero quantities | kept distinct by the usage contract |
| `cost_per_request`, `cost_per_tenant`, `cost_per_app`, `cost_per_feature` | belong to the ledger and pricing work |
| `cache_hit_rate` | the gateway cache reports its own hits; a provider's cached-token discount is a different measure |
| `fallback_cost` | unsupported: no metric joins attempt cost to a fallback transition |
| `tool_call_cost` | unsupported: tool pricing is separately declared or unsupported |

No token quantity or price is ever inferred from a metric label. Cost joins
each actual attempt exactly once; a parent aggregate is never counted twice.

## Quality

| Metric | Status |
| --- | --- |
| `schema_parse_failure_rate` | unsupported: no metric counts a structured-output parse failure |
| `long_context_request_ratio` | unsupported: the gateway does not classify requests by context length |

Quality itself requires business outcomes, labelled evidence and an identified
evaluator or human feedback, none of which the gateway can produce on its own.
The success of an RPC is not the success of the task.

## Safety

Unsupported. The safety layer belongs to the content safety work. A missing
detector produces an unsupported or unknown value, never a reassuring zero.

## Related documents

- [Agent invocation audit](agent-invocation-audit.md) — the audit record that
  carries the per-attempt facts
- [AI Proxy credential fallback](ai-proxy-credential-fallback.md)
- [AI Proxy fallback targets](ai-proxy-fallback-targets.md)
- [AI stream completion evidence](ai-stream-completion-evidence.md)
