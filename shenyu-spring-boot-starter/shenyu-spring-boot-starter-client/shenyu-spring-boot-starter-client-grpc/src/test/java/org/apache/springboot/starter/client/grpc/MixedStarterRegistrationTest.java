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

import io.grpc.BindableService;
import io.grpc.ServerServiceDefinition;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.ShenyuClientRegisterRepositoryFactory;
import org.apache.shenyu.client.grpc.common.annotation.ShenyuGrpcClient;
import org.apache.shenyu.client.grpc.server.GrpcServerBuilder;
import org.apache.shenyu.client.grpc.server.GrpcServerRunner;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientConfiguration;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/** Registration events from the default MVC and gRPC listeners in a single application. */
class MixedStarterRegistrationTest {

    private static final List<String> NAMESPACES = List.of("blue", "green");

    @ParameterizedTest
    @ValueSource(strings = {"local", "nacos"})
    void registersEachProtocolOncePerNamespace(final String discoveryType) {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedConstruction<GrpcServerRunner> server = mockConstruction(GrpcServerRunner.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(mock(ShenyuClientRegisterRepository.class));
            mixedStarters().withPropertyValues("shenyu.discovery.type=" + discoveryType).run(context -> {
                assertThat(context).hasNotFailed();
                assertThat(context.getBean(ClientRegisterConfig.class).getRpcTypeEnum()).isEqualTo(RpcTypeEnum.HTTP);
                assertThat(context.getBean("grpcClientRegisterConfig", ClientRegisterConfig.class).getRpcTypeEnum()).isEqualTo(RpcTypeEnum.GRPC);
                verifyMetadata(publisher);
                if ("local".equals(discoveryType)) {
                    verifyLocalUris(publisher);
                } else {
                    verify(publisher, never()).publishEvent(any(URIRegisterDTO.class));
                }

                clearInvocations(publisher);
                context.publishEvent(new ContextRefreshedEvent(context.getSourceApplicationContext()));
                verify(publisher, never()).publishEvent(any());
            });
        }
    }

    private static ApplicationContextRunner mixedStarters() {
        return new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                        ShenyuSpringMvcClientConfiguration.class, ShenyuGrpcClientConfiguration.class))
                .withBean(GrpcServerBuilder.class, () -> mock(GrpcServerBuilder.class))
                .withBean(HttpController.class)
                .withBean(EchoService.class)
                .withPropertyValues("shenyu.register.registerType=http", "shenyu.register.serverLists=http://localhost:9095",
                        "shenyu.namespace=blue;green",
                        "shenyu.client.http.props[appName]=http-app", "shenyu.client.http.props[contextPath]=/api",
                        "shenyu.client.http.props[host]=127.0.0.1", "shenyu.client.http.props[port]=8080",
                        "shenyu.client.http.props[protocol]=https://",
                        "shenyu.client.grpc.props[contextPath]=/grpc", "shenyu.client.grpc.props[ipAndPort]=127.0.0.2:50051",
                        "shenyu.client.grpc.props[host]=127.0.0.2", "shenyu.client.grpc.props[port]=50051");
    }

    private static void verifyMetadata(final ShenyuClientRegisterEventPublisher publisher) {
        ArgumentCaptor<MetaDataRegisterDTO> metadata = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(publisher, times(4)).publishEvent(metadata.capture());
        for (String namespace : NAMESPACES) {
            assertThat(metadata.getAllValues()).filteredOn(event -> namespace.equals(event.getNamespaceId()))
                    .as("metadata in %s", namespace)
                    .extracting(MetaDataRegisterDTO::getRpcType, MetaDataRegisterDTO::getAppName, MetaDataRegisterDTO::getHost,
                            MetaDataRegisterDTO::getContextPath, MetaDataRegisterDTO::getPath, MetaDataRegisterDTO::getMethodName)
                    .containsExactlyInAnyOrder(
                            tuple("http", "http-app", "127.0.0.1", "/api", "/api/ping", "ping"),
                            tuple("grpc", "127.0.0.2:50051", "127.0.0.2", "/grpc", "/grpc/echo", "echo"));
        }
        assertThat(metadata.getAllValues()).filteredOn(event -> "grpc".equals(event.getRpcType()))
                .allSatisfy(event -> {
                    assertThat(event.getPort()).isEqualTo(50051);
                    assertThat(event.getServiceName()).isEqualTo(EchoGrpc.SERVICE_NAME);
                });
    }

    private static void verifyLocalUris(final ShenyuClientRegisterEventPublisher publisher) {
        ArgumentCaptor<URIRegisterDTO> uris = ArgumentCaptor.forClass(URIRegisterDTO.class);
        verify(publisher, times(4)).publishEvent(uris.capture());
        for (String namespace : NAMESPACES) {
            assertThat(uris.getAllValues()).filteredOn(event -> namespace.equals(event.getNamespaceId()))
                    .as("local URIs in %s", namespace)
                    .extracting(URIRegisterDTO::getRpcType, URIRegisterDTO::getAppName, URIRegisterDTO::getContextPath,
                            URIRegisterDTO::getHost, URIRegisterDTO::getPort, URIRegisterDTO::getProtocol, URIRegisterDTO::getEventType)
                    .containsExactlyInAnyOrder(
                            tuple("http", "http-app", "/api", "127.0.0.1", 8080, "https://", EventType.REGISTER),
                            tuple("grpc", "127.0.0.2:50051", "/grpc", "127.0.0.2", 50051, null, EventType.REGISTER));
        }
    }

    @RestController
    static class HttpController {

        @GetMapping("/ping")
        @ShenyuSpringMvcClient
        public String ping() {
            return "pong";
        }
    }

    // The gRPC listener reads SERVICE_NAME from the enclosing class of the generated base.
    static class EchoGrpc {

        public static final String SERVICE_NAME = "fixture.Echo";

        abstract static class EchoImplBase implements BindableService {

            @Override
            public ServerServiceDefinition bindService() {
                return ServerServiceDefinition.builder(SERVICE_NAME).build();
            }
        }
    }

    static class EchoService extends EchoGrpc.EchoImplBase {

        @ShenyuGrpcClient("/echo")
        public String echo(final String message) {
            return message;
        }
    }
}
