<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements.  See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License.  You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Locally refused AI upstream requests

A provider builds the upstream request through a public extension point, so it can reach the AI Proxy transport with a request the transport cannot send. The transport checks such a request **before** the forwarding attempt is registered, so a request the gateway refuses locally never becomes a provider attempt.

## What the transport refuses

The check happens without contacting the upstream. These requests are refused:

| The request | The gateway status |
| --- | --- |
| declares no HTTP method at all | `500 Internal Server Error` |
| declares a method that cannot form a request line, such as one carrying a space | `502 Bad Gateway` |
| has a destination that is not absolute, or declares no host | `502 Bad Gateway` |
| has a destination whose scheme is not HTTP or HTTPS | `502 Bad Gateway` |
| has a destination whose port is outside the transport port range | `502 Bad Gateway` |
| has a body that exceeds the transport size limit | `413 Payload Too Large` |

A method that is present but that the upstream does not know is **sent**. The upstream answer to such a method is an upstream fact, not a local refusal.

A request without headers is **sent** as well. Headers are optional for an upstream request.

## Why the two statuses differ

A request the gateway could not build at all is a fault on the gateway side, so it is reported as an internal server error. A destination the gateway could not reach is where the upstream would have been, so it keeps the bad gateway status the gateway reports for an unreachable destination.

## What a refusal leaves behind

A refused request leaves no attempt record, does not increment the retry count, and does not reach the fallback decision. The refusal is reported to the caller as an attempt outcome rather than as an error signal, so the retry classification never sees it and the transport is not asked to send the same unsendable request again.

The practical consequence for monitoring: the provider attempt population measured by the AI Proxy attempt metric contains only the requests that actually reached a provider. A locally refused request is absent from it, and its retry count is absent rather than zero. A request that did reach the upstream and did not retry still reports zero.

## Implementing a transport

`AiProxyTransport.precheck` has an accepting default, so an existing transport keeps its previous behavior. A transport that applies its own limits can override it:

```java
private static final int MAX_SUPPORTED_PORT = 65535;

@Override
public void precheck(final AiUpstreamRequest request) {
    final int port = request.getUri().getPort();
    if (port > MAX_SUPPORTED_PORT) {
        throw new AiProxyException(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION,
                "AI upstream request must declare a reachable destination port", null);
    }
}
```

The two local kinds are `LOCAL_REQUEST_REJECTION`, which maps to `500`, and `LOCAL_DESTINATION_REJECTION`, which maps to `502`.
