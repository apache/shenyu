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

# AI Prompt message compatibility

With an unbound rule, `aiPrompt` adds a prefix or suffix only when the corresponding role and text are both nonblank. The [detected protocol](../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-prompt/README.md) determines which field receives them.

| Request shape | Forwarded body |
| --- | --- |
| Chat with a nonempty `messages` array | A configured prefix precedes the original messages and a configured suffix follows them. Both can be used together. Without either pair the original body is forwarded verbatim. |
| Chat with tool calls and results | The existing messages retain their order and JSON types. Function arguments and JSON-shaped tool result text remain strings. Explicit nulls, structured content parts, tool definitions and call IDs are preserved. |
| Chat with empty or null `messages` | The original body is forwarded verbatim. |
| Responses with string `input` | When adding a prefix or suffix, the plugin wraps the original text in a user item. With neither configured, it preserves the original body. |
| Responses with array `input` | A configured prefix and suffix surround the existing items. Function call outputs retain their types and order. Existing `instructions` are preserved. |

When decoration adds a message, compare parsed JSON for the existing fields.
Whitespace and escape spelling can change when the body is serialized.


## Rules bound to a published registry alias

A rule with a `registryAlias` selects the stable or canary manifest for the authenticated tenant at admission. Its rendered output is one system-role string. Use an independently authenticated principal and an operator-maintained mapping. The [registry guide](ai-prompt-registry.md) gives a complete release example.

| Input on a bound rule | Result |
| --- | --- |
| Chat `POST /v1/chat/completions` with nonempty `messages` | A new system message precedes the original messages. Existing roles, content parts, tool calls, IDs, argument strings and result messages keep their JSON types and order. |
| Responses `POST /v1/responses` | The rendered text precedes existing top-level `instructions`, separated by a newline. String and array `input` and function-call output items retain their structure. |
| Missing, extra, incorrectly typed or oversized template variables | The request fails before forwarding. A variable is inserted literally into the fixed system message and cannot add a JSON role or message. |
| Missing principal or tenant mapping, or an unavailable alias | No upstream request is sent. A later complete namespace snapshot supplies the current release after reconnect. |

A bound route requires a valid JSON object and a supported endpoint. The proxy rejects a conflicting client protocol with HTTP 403 before sending a request upstream. Use conversion mode for these routes because rendering changes the request body.

The binding consumes the top-level `shenyu_prompt_variables` field. It does not execute another model. JSON whitespace and escape spelling may change during serialization.
