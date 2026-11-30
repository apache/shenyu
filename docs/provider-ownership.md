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

# Provider ownership in the HTTP, AI Proxy and Agent Gateway plugins

A contributor adding an outbound service credential needs to find three owners. These are
the component that resolves the secret, the adapter that puts it on the
wire, and the component that can safely close the client. These boundaries
differ between AI Proxy, managed remote MCP servers and ordinary HTTP forwarding.

## Where each responsibility lives

| Responsibility | Existing owner | Reuse boundary |
| --- | --- | --- |
| Request execution and provider selection | [ShenyuPlugin] and [AiProxyProviderFactory] | The gateway invokes plugins in its request chain. Within AI Proxy the starter collects Spring provider beans. The factory rejects duplicate normalized names at construction and rejects an unknown name at lookup. A provider prepares an upstream request for the selected protocol. |
| Endpoint discovery and selection | [DivideUpstreamDataHandler], [UpstreamCheckTask] and [LoadBalancerFactory] | Divide maps discovery updates into per-selector upstreams. The health task maintains healthy snapshots. The load-balancer factory resolves an algorithm through ShenYu SPI. These are separate decisions from authorizing an endpoint to receive a service credential. |
| HTTP clients and pools | [DefaultUpstreamPoolGroupRegistry] and [AiProxyPluginConfiguration] | The HTTP client registry disposes the connection providers it owns for named groups. The default AI transport has its own starter-managed resources with a close hook. Supplying an application-owned AI transport prevents creation of those default resources. Neither pool owner selects the credential. |
| Provider payloads and outbound authentication | [OpenAi] and [WebClientAiProxyTransport] | The OpenAI adapter checks provider capabilities and prepares the endpoint, payload and configured credential placement, including header or query authentication. The transport sends the prepared request and exposes the response body. |
| Response usage | [AiUpstreamUsageTap] | The tap observes bounded data from the existing upstream body subscription. It can inspect supported JSON or SSE and leaves the bytes for downstream processing. Reusing this observation point preserves the subscription that owns cancellation and buffer cleanup. |
| Versioned credential sources | [ManagedRemoteMcpCatalog], [FileRemoteServiceCredentialResolver] and [RemoteServerBinding] | Plugin updates run on a serialized configuration worker. The file resolver checks the mounted file against the configured server name, endpoint, credential reference and version. The binding separately checks the endpoint allow-list and resolved target. Resolution errors omit secret-store details. |
| MCP session ownership | [RemoteCatalogLifecycle] | The catalog owns the directory generations and endpoint clients. A subscribed operation leases a generation. Completion, error and cancellation release the lease so updates can retire old clients safely. The file resolver owns only its credential input stream. |

## First candidate for reuse

Consider rotating the credential for one explicitly configured AI upstream.
Today [AiProxyPlugin] can authenticate an incoming proxy key using a
selector-scoped mapping and use the mapped real key in the request configuration.
[OpenAi] consumes that configuration to prepare the upstream request. Managed
remote MCP already demonstrates a different part of the flow by resolving a
versioned credential for a trusted target before a request needs it.

The smallest pilot suggested in [#8063] is to investigate sharing the
**preparation of a target-bound outbound credential** across the two paths.
The MCP credential object contains bearer-specific authorization. AI provider
adapters also support other placements. A shared preparation step would
therefore need to preserve target and version checks while leaving wire
formatting to each adapter. The existing inbound proxy-key mapping and the
transport pool lifecycle have separate owners.

A pilot can be evaluated with two configured targets and two credential
versions. An attempt using target A must never send its credential to B.
Preparing the next version should exercise resolution failures, in-flight
requests and cancellation as well as successful rotation. The applicable
revocation policy and lifetime of prepared credentials need to be settled
with the resource lifecycle work in [#8061]. The inventory above describes
the current implementation. The pilot is proposed work.

[ShenyuPlugin]: ../shenyu-plugin/shenyu-plugin-api/src/main/java/org/apache/shenyu/plugin/api/ShenyuPlugin.java
[AiProxyProviderFactory]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/AiProxyProviderFactory.java
[DivideUpstreamDataHandler]: ../shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide/src/main/java/org/apache/shenyu/plugin/divide/handler/DivideUpstreamDataHandler.java
[UpstreamCheckTask]: ../shenyu-loadbalancer/src/main/java/org/apache/shenyu/loadbalancer/cache/UpstreamCheckTask.java
[LoadBalancerFactory]: ../shenyu-loadbalancer/src/main/java/org/apache/shenyu/loadbalancer/factory/LoadBalancerFactory.java
[DefaultUpstreamPoolGroupRegistry]: ../shenyu-plugin/shenyu-plugin-httpclient/src/main/java/org/apache/shenyu/plugin/httpclient/config/DefaultUpstreamPoolGroupRegistry.java
[AiProxyPluginConfiguration]: ../shenyu-spring-boot-starter/shenyu-spring-boot-starter-plugin/shenyu-spring-boot-starter-plugin-ai-proxy/src/main/java/org/apache/shenyu/springboot/starter/plugin/ai/proxy/AiProxyPluginConfiguration.java
[OpenAi]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/provider/OpenAi.java
[WebClientAiProxyTransport]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/transport/WebClientAiProxyTransport.java
[AiUpstreamUsageTap]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/service/observation/AiUpstreamUsageTap.java
[ManagedRemoteMcpCatalog]: ../shenyu-plugin/shenyu-plugin-agent-gateway/src/main/java/org/apache/shenyu/plugin/agent/gateway/remote/ManagedRemoteMcpCatalog.java
[FileRemoteServiceCredentialResolver]: ../shenyu-plugin/shenyu-plugin-agent-gateway/src/main/java/org/apache/shenyu/plugin/agent/gateway/remote/FileRemoteServiceCredentialResolver.java
[RemoteServerBinding]: ../shenyu-plugin/shenyu-plugin-agent-gateway/src/main/java/org/apache/shenyu/plugin/agent/gateway/remote/RemoteServerBinding.java
[RemoteCatalogLifecycle]: ../shenyu-plugin/shenyu-plugin-agent-gateway/src/main/java/org/apache/shenyu/plugin/agent/gateway/remote/RemoteCatalogLifecycle.java
[AiProxyPlugin]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/AiProxyPlugin.java
[#8063]: https://github.com/apache/shenyu/issues/8063
[#8061]: https://github.com/apache/shenyu/issues/8061
