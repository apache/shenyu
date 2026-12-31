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

import com.google.protobuf.Struct;
import com.google.protobuf.Value;
import io.grpc.BindableService;
import io.grpc.MethodDescriptor;
import io.grpc.ServerBuilder;
import io.grpc.ServerServiceDefinition;
import io.grpc.protobuf.ProtoUtils;
import io.grpc.stub.ServerCalls;
import io.grpc.stub.StreamObserver;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.grpc.common.annotation.ShenyuGrpcClient;
import org.apache.shenyu.client.grpc.server.GrpcServerBuilder;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.WebApplicationType;
import org.springframework.boot.autoconfigure.EnableAutoConfiguration;
import org.springframework.boot.builder.SpringApplicationBuilder;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RestController;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.time.Duration;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Opt-in smoke test against an isolated Admin and gateway running on loopback. */
@EnabledIfSystemProperty(named = "shenyu.test.mixed-gateway", matches = "true")
class MixedStarterGatewayTest {

    private static final Logger LOG = LoggerFactory.getLogger(MixedStarterGatewayTest.class);

    private static final Duration REQUEST_TIMEOUT = Duration.ofSeconds(3);

    private static final Duration SYNC_TIMEOUT = Duration.ofSeconds(30);

    private static final int CANNOT_FIND_HEALTHY_UPSTREAM_URL = -119;

    private static final int GRPC_CLIENT_NULL = 436;

    private final HttpClient client = HttpClient.newBuilder().connectTimeout(REQUEST_TIMEOUT).build();

    @Test
    void keepsTheOtherProtocolReachableWhenOneRegistrationGoesOffline() throws IOException, InterruptedException {
        final int httpPort = Integer.getInteger("shenyu.test.mixed-http-port", 18180);
        final int grpcPort = Integer.getInteger("shenyu.test.mixed-grpc-port", 18181);
        final String admin = System.getProperty("shenyu.test.admin-url", "http://127.0.0.1:19095");
        final String gateway = System.getProperty("shenyu.test.gateway-url", "http://127.0.0.1:19195");
        try (ConfigurableApplicationContext context = new SpringApplicationBuilder(Fixture.class, HttpProbe.class, GrpcProbe.class)
                .web(WebApplicationType.SERVLET)
                .run("--server.port=" + httpPort, "--server.address=127.0.0.1",
                        "--shenyu.register.registerType=http", "--shenyu.register.serverLists=" + admin,
                        "--shenyu.register.props.username=admin", "--shenyu.register.props.password=123456",
                        "--shenyu.discovery.type=local",
                        "--shenyu.client.http.props.appName=mixed-http-fixture", "--shenyu.client.http.props.contextPath=/mixed-http",
                        "--shenyu.client.http.props.host=127.0.0.1", "--shenyu.client.http.props.port=" + httpPort,
                        "--shenyu.client.grpc.props.contextPath=/mixed-grpc", "--shenyu.client.grpc.props.host=127.0.0.1",
                        "--shenyu.client.grpc.props.port=" + grpcPort, "--shenyu.client.grpc.props.ipAndPort=127.0.0.1:" + grpcPort)) {
            final HttpRequest http = HttpRequest.newBuilder(URI.create(gateway + "/mixed-http/ping")).timeout(REQUEST_TIMEOUT).GET().build();
            final HttpRequest grpc = grpcRequest(gateway);
            await().alias("Gateway forwards to the registered Spring MVC port").atMost(SYNC_TIMEOUT).untilAsserted(() -> verifyHttp(http));
            await().alias("Gateway forwards to the registered gRPC port").atMost(SYNC_TIMEOUT).untilAsserted(() -> verifyGrpc(grpc));

            final ShenyuClientRegisterRepository repository = context.getBean(ShenyuClientRegisterRepository.class);
            final ClientRegisterConfig mvcConfig = context.getBean("springMvcClientRegisterConfig", ClientRegisterConfig.class);
            final ClientRegisterConfig grpcConfig = context.getBean("grpcClientRegisterConfig", ClientRegisterConfig.class);

            // Keep both listeners running so only the registration change can take a route offline.
            repository.offline(uri(mvcConfig, EventType.OFFLINE));
            awaitOffline(http, CANNOT_FIND_HEALTHY_UPSTREAM_URL);
            verifyGrpc(grpc);

            repository.persistURI(uri(mvcConfig, EventType.REGISTER));
            await().alias("HTTP is registered again").atMost(SYNC_TIMEOUT).untilAsserted(() -> verifyHttp(http));
            verifyGrpc(grpc);

            repository.offline(uri(grpcConfig, EventType.OFFLINE));
            awaitOffline(grpc, GRPC_CLIENT_NULL);
            verifyHttp(http);
        }
    }

    private URIRegisterDTO uri(final ClientRegisterConfig config, final EventType eventType) {
        return URIRegisterDTO.builder()
                .namespaceId(config.getNamespace().get(0))
                .rpcType(config.getRpcTypeEnum().getName())
                .appName(config.getRpcTypeEnum() == RpcTypeEnum.GRPC ? config.getIpAndPort() : config.getAppName())
                .contextPath(config.getContextPath())
                .protocol(config.getProtocol())
                .host(config.getHost())
                .port(config.getPort())
                .eventType(eventType)
                .build();
    }

    private void awaitOffline(final HttpRequest request, final int errorCode) {
        await().alias("Gateway drops the upstream for " + request.uri()).atMost(SYNC_TIMEOUT).untilAsserted(() -> {
            final HttpResponse<String> response = client.send(request, HttpResponse.BodyHandlers.ofString());
            assertTrue(response.body().stripLeading().startsWith("{"), response.body());
            assertEquals(errorCode, JsonUtils.toJsonNode(response.body()).path("code").asInt(), response.body());
            logResponse(response);
        });
    }

    private void verifyHttp(final HttpRequest request) throws IOException, InterruptedException {
        final HttpResponse<String> response = client.send(request, HttpResponse.BodyHandlers.ofString());
        assertEquals(200, response.statusCode(), response.body());
        assertEquals("mixed-http-response", response.body());
        logResponse(response);
    }

    private HttpRequest grpcRequest(final String gateway) {
        return HttpRequest.newBuilder(URI.create(gateway + "/mixed-grpc/echo")).timeout(REQUEST_TIMEOUT)
                .header("Content-Type", "application/json")
                .POST(HttpRequest.BodyPublishers.ofString("""
                        {"data":[{"message":"gateway-probe"}]}
                        """)).build();
    }

    private void verifyGrpc(final HttpRequest request) throws IOException, InterruptedException {
        final HttpResponse<String> response = client.send(request, HttpResponse.BodyHandlers.ofString());
        assertEquals(200, response.statusCode(), response.body());
        assertEquals("grpc:gateway-probe", JsonUtils.toJsonNode(response.body()).path(0).path("message").asText(), response.body());
        logResponse(response);
    }

    private void logResponse(final HttpResponse<String> response) {
        LOG.info("Gateway {} returned {} {}", response.uri().getPath(), response.statusCode(), response.body());
    }

    @Configuration(proxyBeanMethods = false)
    @EnableAutoConfiguration
    static class Fixture {

        @Bean
        GrpcServerBuilder grpcServerBuilder(final Environment environment) {
            final int port = environment.getRequiredProperty("shenyu.client.grpc.props.port", Integer.class);
            return () -> ServerBuilder.forPort(port);
        }
    }

    @RestController
    static class HttpProbe {

        @GetMapping("/ping")
        @ShenyuSpringMvcClient
        public String ping() {
            return "mixed-http-response";
        }
    }

    // Mirror the generated gRPC class shape used by the registration listener to find SERVICE_NAME.
    static class MixedProbeGrpc {

        public static final String SERVICE_NAME = "fixture.MixedProbe";

        abstract static class MixedProbeImplBase implements BindableService {

            private static final MethodDescriptor<Struct, Struct> ECHO =
                    MethodDescriptor.<Struct, Struct>newBuilder().setType(MethodDescriptor.MethodType.UNARY)
                            .setFullMethodName(MethodDescriptor.generateFullMethodName(SERVICE_NAME, "echo"))
                            .setRequestMarshaller(ProtoUtils.marshaller(Struct.getDefaultInstance()))
                            .setResponseMarshaller(ProtoUtils.marshaller(Struct.getDefaultInstance())).build();

            @Override
            public final ServerServiceDefinition bindService() {
                return ServerServiceDefinition.builder(SERVICE_NAME).addMethod(ECHO, ServerCalls.asyncUnaryCall(this::echo)).build();
            }

            abstract void echo(Struct request, StreamObserver<Struct> observer);
        }
    }

    static class GrpcProbe extends MixedProbeGrpc.MixedProbeImplBase {

        @Override
        @ShenyuGrpcClient("/echo")
        public void echo(final Struct request, final StreamObserver<Struct> observer) {
            final String message = request.getFieldsOrThrow("message").getStringValue();
            observer.onNext(Struct.newBuilder().putFields("message", Value.newBuilder().setStringValue("grpc:" + message).build()).build());
            observer.onCompleted();
        }
    }
}
