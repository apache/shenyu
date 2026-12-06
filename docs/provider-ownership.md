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

## Shared outbound credential preparation

[OutboundCredentialProvider] prepares a [target-bound credential][PreparedOutboundCredential]
on a configuration worker. The target includes the protocol capability, owner,
namespace, exact configured endpoint (including any base path), reference and
immutable version. The [mounted source][MountedOutboundCredentialProvider]
opens at most one bounded document for a preparation, verifies its binding
independently, and closes the stream before publishing the prepared result.
A source failure produces a fixed diagnostic without its path, parser input
or backend exception.

[FileRemoteServiceCredentialResolver] adapts this source to the existing MCP
bearer document and retains the MCP endpoint allowlist, own protocol profile,
and directory-generation client leases. [AiSelectorCredentials] admits
subscriptions to a prepared version and rotates it on a trusted selector update.
[OpenAi] owns the header or query formatting and [WebClientAiProxyTransport]
retains its existing client and pool. An admitted request holds its version
until its response writer finishes, fails or is cancelled. Retirement prevents
new admissions and drops the generation's reference to the secret. JVM strings
already held by an admitted adapter are released through its normal request
lifetime.

The [AI Proxy configuration example][AI-managed-credentials] shows the
operator file, selector handle, rotation and failure behavior. The pilot uses
existing application injection and the existing plugin chain. General-purpose
SDK leases and executor sharing remain tracked in [#8061] and [#8009].

[OutboundCredentialProvider]: ../shenyu-plugin/shenyu-plugin-api/src/main/java/org/apache/shenyu/plugin/api/credential/OutboundCredentialProvider.java
[PreparedOutboundCredential]: ../shenyu-plugin/shenyu-plugin-api/src/main/java/org/apache/shenyu/plugin/api/credential/PreparedOutboundCredential.java
[MountedOutboundCredentialProvider]: ../shenyu-plugin/shenyu-plugin-base/src/main/java/org/apache/shenyu/plugin/base/credential/MountedOutboundCredentialProvider.java
[AiSelectorCredentials]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/src/main/java/org/apache/shenyu/plugin/ai/proxy/enhanced/handler/AiSelectorCredentials.java
[AI-managed-credentials]: ../shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-proxy/README.md#managed-outbound-credentials
[#8009]: https://github.com/apache/shenyu/issues/8009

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
