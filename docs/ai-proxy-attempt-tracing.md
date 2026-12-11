# AI Proxy attempt tracing

The AI Proxy can represent each upstream attempt as a trace span, so that an
operator reads one upstream call in the trace of the request that caused it.

The AI Proxy does not depend on a tracing implementation. The plugin module
owns the extension point (`AiAttemptTracer`); the OpenTelemetry implementation
lives in the AI Proxy starter. A deployment that does not trace the gateway
observes exactly the behavior it observed before this feature existed: no span,
no attribute, no cost beyond one guard.

## Enabling it

Tracing is opt-in. The presence of a tracing library on the classpath is not
enough, because a library does not mean a configured tracer.

```yaml
shenyu:
  plugins:
    ai:
      proxy:
        tracing:
          enabled: true
```

With the flag on, the starter needs a tracer. It uses the application-owned
`OpenTelemetry` bean when there is one, and otherwise the `tracingTracer` bean
of the ShenYu tracing starter. If neither exists, startup fails with a clear
error rather than silently producing no spans.

A deployment that wants different spans can supply its own `AiAttemptTracer`
bean; that bean wins over the built-in one.

## The span

One span per upstream attempt that the AI Proxy actually started.

| Property | Value |
| --- | --- |
| Name | `llm.call` |
| Kind | `CLIENT` |
| Parent | the gateway server span of the request, from the explicitly propagated trace context |

Only the parent span identity is carried over. Baggage and unrelated
application data never reach the attempt span.

### When it starts and ends

The span starts when the attempt starts, that is, when the upstream request is
handed to the transport.

The span ends when the upstream body was consumed, completed, failed or was
cancelled. It does **not** end when the upstream response headers arrived: the
body is part of the upstream exchange, and a span that ended at the headers
would hide the body duration.

A cancelled attempt ends its span with the cancelled outcome, so a span is
never reported as a successful attempt that happened to be abandoned.

Because the span and the shared attempt record end at the same point, the
`llm.call` span and the corresponding audit record always agree.

### Attributes

| Attribute | Meaning |
| --- | --- |
| `shenyu.ai.request_id` | the shared request identifier |
| `shenyu.ai.tenant` | the trusted deployment scope, when known |
| `shenyu.ai.attempt` | the one-based attempt sequence within the logical request |
| `shenyu.ai.kind` | the selection phase: `primary`, `retry`, `fallback` or `repair` |
| `shenyu.ai.streaming` | whether the attempt was selected in streaming mode |
| `shenyu.ai.provider` | the selected provider |
| `shenyu.ai.client_protocol` | the protocol accepted from the client |
| `shenyu.ai.target_protocol` | the protocol sent to the provider, when it differs |
| `shenyu.ai.requested_model` | the model requested by the client, when known |
| `shenyu.ai.resolved_model` | the model in the constructed upstream request, when known |
| `shenyu.ai.status` | the upstream status, when a response was received |
| `shenyu.ai.outcome` | the semantic outcome: `success`, `rejected`, `rate_limited`, `timeout`, `cancelled` or `error` |

The client protocol and the target protocol are separate attributes, because the
client protocol is the accepted wire contract while the target protocol is the
provider-native contract after routing.

A value the gateway did not observe is left out. A missing value is never
reported as a zero and never as a placeholder.

### What it does not carry

The span carries no request body, no prompt, no response content, no
credential, no api key, no session identifier and no raw user identifier.

The tenant is carried, because a tenant is a trusted deployment scope the
operator already sees. The subject and the api key identify a user or a
credential, and they stay out of the default profile.

## Relationship to the other observations

The `llm.call` span is one view of the same attempt facts that the shared
observation reports. It adds no new measurement:

- the attempt boundaries reported by
  [the attempt timing boundaries](agent-invocation-audit.md) are measured on
  the same attempt;
- the usage and audit records of an attempt describe the same upstream call.

If a fact is absent from the audit record, it is absent from the span too.

## Extending the span

A deployment that needs other attributes can supply its own `AiAttemptTracer`
bean. The extension point receives the trusted request snapshot, the attempt
number, the attempt kind, the resolved route, the streaming flag and the
reactor context that carries the parent.

An implementation must keep the bounded profile above: no content, no
credential, no raw user identifier, and no placeholder for an unobserved value.
