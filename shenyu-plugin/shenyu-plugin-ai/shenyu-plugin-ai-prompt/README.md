# shenyu-plugin-ai-prompt

The prompt plugin injects fixed prompt items into AI protocol request bodies before
they are forwarded to the model provider: a prepend item
(`{"role": preRole, "content": prepend}`) at the head of the conversation and an append
item (`{"role": postRole, "content": append}`) at its tail. Each item requires
both a nonblank role and nonblank content. A missing field, JSON `null`, an
empty string or whitespace alone disables only that item. Valid values retain
their original whitespace.

## How it works

- Before rewriting a body, the plugin checks that it contains one JSON object with
  no duplicate fields. It passes malformed JSON, trailing content and non-object
  roots through unchanged so downstream validation sees the original input.
- The plugin resolves the request protocol once through the shared AI protocol detector
  (request path, then header hints, then body shape, only when the stronger levels are
  inconclusive) and injects per protocol:
  - `openai-chat`: the items are injected at the head and tail of `messages`. A request
    without a non empty `messages` array is forwarded unchanged.
  - `openai-responses`: the items are injected at the head and tail of the `input`
    items. A **string** `input` is first converted to the equivalent items array
    (`[{"role": "user", "content": <string>}]`), then the configured items are injected,
    and the resulting array replaces `input` before the request is forwarded. An
    `input` that is missing or neither a string nor an array is forwarded unchanged.
- A recognized path takes precedence over the body shape. With a valid prompt
  item, the plugin records the detected protocol before attempting injection,
  even when the expected input field is absent. The AI proxy rejects a different
  client protocol with HTTP 403 before contacting an upstream.
- When the protocol stays unknown or neither item is valid, the prompt plugin
  leaves the body unchanged and adds no protocol requirement.
- Responses injection preserves the other fields, including explicit nulls, and
  keeps JSON text in strings such as function arguments intact.
- The plugin publishes the bounded wire view of the request body once and, when the
  decoration changes the body, publishes a new effective generation. Chat views
  include a bounded message overview. Responses views expose structural metadata
  only and keep the message list empty.

## Configuration

Plugin level (`config` of the plugin):

| field | type | default | description |
| --- | --- | --- | --- |
| `prepend` | string | null | content of the item injected before the conversation |
| `preRole` | string | null | role of the injected prepend item |
| `append` | string | null | content of the item injected after the conversation |
| `postRole` | string | null | role of the injected append item |

Rule level (`handle` of the rule): the same four fields; a non null handle replaces the
plugin level values for that rule.

Example:

```json
{
  "prepend": "Answer only in English.",
  "preRole": "system",
  "append": "Cite your sources.",
  "postRole": "system"
}
```
