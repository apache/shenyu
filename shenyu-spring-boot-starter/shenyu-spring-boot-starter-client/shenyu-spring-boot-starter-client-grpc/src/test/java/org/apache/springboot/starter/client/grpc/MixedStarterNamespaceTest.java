/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.springboot.starter.client.grpc;

import com.fasterxml.jackson.databind.JsonNode;
import org.apache.shenyu.common.utils.JsonUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;
import org.springframework.boot.WebApplicationType;
import org.springframework.boot.builder.SpringApplicationBuilder;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.client.SimpleClientHttpRequestFactory;
import org.springframework.web.client.RestClient;

import java.net.URI;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.awaitility.Awaitility.await;

/** Opt-in readback of mixed starter registrations from a disposable H2 Admin. */
@EnabledIfSystemProperty(named = "shenyu.test.mixed-namespaces", matches = "true")
class MixedStarterNamespaceTest {

    private static final Duration REQUEST_TIMEOUT = Duration.ofSeconds(3);

    private static final String PAGE = "currentPage=1&pageSize=10&namespaceId={namespace}";

    @Test
    void persistsBothProtocolsInEachNamespace() {
        final String adminUrl = System.getProperty("shenyu.test.admin-url", "http://127.0.0.1:19095");
        final int httpPort = Integer.getInteger("shenyu.test.mixed-http-port", 18180);
        final int grpcPort = Integer.getInteger("shenyu.test.mixed-grpc-port", 18181);
        assertThat(URI.create(adminUrl).getHost()).as("disposable Admin").isIn("127.0.0.1", "localhost", "[::1]");
        assertThat(grpcPort).isNotEqualTo(httpPort);
        final RestClient admin = login(adminUrl);
        final Map<String, String> plugins = new HashMap<>();
        data(admin.get().uri("/plugin-template/all")).forEach(plugin -> plugins.put(plugin.path("name").asText(), plugin.path("id").asText()));
        assertThat(plugins).containsKeys("divide", "grpc", "contextPath");
        final List<String> namespaces = List.of(createNamespace(admin, plugins, "mixed-blue"), createNamespace(admin, plugins, "mixed-green"));
        assertThat(namespaces).doesNotHaveDuplicates();

        try (ConfigurableApplicationContext context = startApplication(adminUrl, namespaces, httpPort, grpcPort)) {
            await().alias("Mixed registrations in Admin").pollInterval(Duration.ofMillis(500)).atMost(Duration.ofSeconds(30)).untilAsserted(() -> {
                for (String namespace : namespaces) {
                    verifyMetadata(admin, namespace, "127.0.0.1:" + grpcPort);
                    verifySelector(admin, namespace, plugins.get("divide"), "/mixed-http", "127.0.0.1:" + httpPort);
                    verifySelector(admin, namespace, plugins.get("grpc"), "/mixed-grpc", "127.0.0.1:" + grpcPort);
                }
            });
        }
    }

    private ConfigurableApplicationContext startApplication(final String adminUrl, final List<String> namespaces, final int httpPort, final int grpcPort) {
        return new SpringApplicationBuilder(MixedStarterGatewayTest.Fixture.class,
                MixedStarterGatewayTest.HttpProbe.class, MixedStarterGatewayTest.GrpcProbe.class)
                .web(WebApplicationType.SERVLET)
                .run("--server.port=" + httpPort, "--server.address=127.0.0.1",
                        "--shenyu.register.registerType=http", "--shenyu.register.serverLists=" + adminUrl,
                        "--shenyu.register.props.username=admin", "--shenyu.register.props.password=123456",
                        "--shenyu.discovery.type=local", "--shenyu.namespace=" + String.join(";", namespaces),
                        "--shenyu.client.http.props.appName=mixed-http-fixture", "--shenyu.client.http.props.contextPath=/mixed-http",
                        "--shenyu.client.http.props.host=127.0.0.1", "--shenyu.client.http.props.port=" + httpPort,
                        "--shenyu.client.grpc.props.contextPath=/mixed-grpc", "--shenyu.client.grpc.props.host=127.0.0.1",
                        "--shenyu.client.grpc.props.port=" + grpcPort, "--shenyu.client.grpc.props.ipAndPort=127.0.0.1:" + grpcPort);
    }

    private RestClient login(final String adminUrl) {
        final SimpleClientHttpRequestFactory requests = new SimpleClientHttpRequestFactory();
        requests.setConnectTimeout(REQUEST_TIMEOUT);
        requests.setReadTimeout(REQUEST_TIMEOUT);
        final RestClient client = RestClient.builder().baseUrl(adminUrl).requestFactory(requests).build();
        final JsonNode login = data(client.post().uri("/platform/login").body(Map.of("userName", "admin", "password", "123456")));
        final String token = login.path("token").asText("");
        assertThat(token).isNotBlank();
        return client.mutate().defaultHeader("X-Access-Token", token).build();
    }

    private String createNamespace(final RestClient admin, final Map<String, String> plugins, final String name) {
        final JsonNode created = data(admin.post().uri("/namespace/insertOrUpdate").body(Map.of("name", name, "description", "Mixed starter fixture")));
        final String namespace = created.path("namespaceId").asText("");
        assertThat(namespace).isNotBlank();
        for (String plugin : List.of("divide", "grpc", "contextPath")) {
            data(admin.post().uri("/namespace-plugin/{namespace}/{plugin}", namespace, plugins.get(plugin)));
        }
        data(admin.post().uri("/namespace-plugin/enabledByNamespace")
                .body(Map.of("namespaceId", namespace, "ids", List.of(plugins.get("grpc")), "enabled", true)));
        return namespace;
    }

    private JsonNode data(final RestClient.RequestHeadersSpec<?> request) {
        final JsonNode response = request.retrieve().body(JsonNode.class);
        assertThat(response).isNotNull();
        assertThat(response.path("code").asInt()).as("Admin API: %s", response.path("message").asText()).isEqualTo(200);
        return response.path("data");
    }

    private void verifyMetadata(final RestClient admin, final String namespace, final String grpcAddress) {
        final JsonNode rows = data(admin.get().uri("/meta-data/queryList?" + PAGE, namespace)).path("dataList");
        assertThat(rows).as("metadata in %s", namespace)
                .extracting(row -> row.path("namespaceId").asText(), row -> row.path("rpcType").asText(), row -> row.path("appName").asText(),
                        row -> row.path("path").asText(), row -> row.path("serviceName").asText(), row -> row.path("methodName").asText())
                .containsExactlyInAnyOrder(
                        tuple(namespace, "http", "mixed-http-fixture", "/mixed-http/ping", MixedStarterGatewayTest.HttpProbe.class.getName(), "ping"),
                        tuple(namespace, "grpc", grpcAddress, "/mixed-grpc/echo", MixedStarterGatewayTest.MixedProbeGrpc.SERVICE_NAME, "echo"));
    }

    private void verifySelector(final RestClient admin, final String namespace, final String pluginId, final String contextPath, final String address) {
        final JsonNode rows = data(admin.get().uri("/selector?" + PAGE + "&pluginId={plugin}", namespace, pluginId)).path("dataList");
        assertThat(rows).as("%s selector in %s", contextPath, namespace).hasSize(1);
        assertThat(rows.get(0).path("namespaceId").asText()).isEqualTo(namespace);
        final JsonNode selector = data(admin.get().uri("/selector/{id}", rows.get(0).path("id").asText()));
        assertThat(selector.path("namespaceId").asText()).isEqualTo(namespace);
        assertThat(selector.path("pluginId").asText()).isEqualTo(pluginId);
        assertThat(selector.path("name").asText()).isEqualTo(contextPath);
        assertThat(selector.path("discoveryVO").path("namespaceId").asText()).isEqualTo(namespace);
        assertThat(selector.path("discoveryVO").path("discoveryType").asText()).isEqualTo("local");
        assertThat(selector.path("discoveryUpstreams")).as("%s discovery in %s", contextPath, namespace)
                .extracting(upstream -> upstream.path("url").asText()).containsExactly(address);
        final String handle = selector.path("handle").asText("");
        assertThat(handle).isNotBlank();
        assertThat(JsonUtils.toJsonNode(handle)).as("%s handle in %s", contextPath, namespace)
                .extracting(upstream -> upstream.path("namespaceId").asText(), upstream -> upstream.path("upstreamUrl").asText())
                .containsExactly(tuple(namespace, address));
    }
}
