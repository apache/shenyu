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

package org.apache.shenyu.springboot.starter.client.spring.websocket;

import org.apache.shenyu.client.auto.config.ClientRegisterConfiguration;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.ShenyuClientRegisterRepositoryFactory;
import org.apache.shenyu.client.core.register.extractor.RpcApiBeansExtractor;
import org.apache.shenyu.client.core.register.registrar.MateDataApiRegistrarImpl;
import org.apache.shenyu.client.core.register.registrar.UriApiRegistrarImplImpl;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.client.springmvc.register.SpringMvcApiBeansExtractor;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientConfiguration;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientInfoRegisterConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.stereotype.Controller;
import org.springframework.web.bind.annotation.RequestMapping;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/** API and URI publication with both the MVC and WebSocket starters in one context. */
class MixedStarterUriRegistrationTest {

    @Test
    void testLocalUriRegistrationUsesEachStarterConfiguration() {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(mock(ShenyuClientRegisterRepository.class));
            mixedStarters().withBean(RpcApiBeansExtractor.class, () -> mock(RpcApiBeansExtractor.class))
                    .run(context -> {
                        assertThat(context).hasNotFailed();
                        assertEquals(RpcTypeEnum.HTTP, context.getBean(ClientRegisterConfig.class).getRpcTypeEnum());
                        UriApiRegistrarImplImpl registrar = context.getBean(UriApiRegistrarImplImpl.class);
                        registrar.register(registrableBean(RpcTypeEnum.HTTP));
                        registrar.register(registrableBean(RpcTypeEnum.WEB_SOCKET));

                        ArgumentCaptor<URIRegisterDTO> uri = ArgumentCaptor.forClass(URIRegisterDTO.class);
                        verify(publisher, times(2)).publishEvent(uri.capture());
                        URIRegisterDTO http = uri.getAllValues().get(0);
                        assertEquals("http", http.getRpcType());
                        assertEquals("https://", http.getProtocol());
                        assertEquals("/http", http.getContextPath());
                        assertEquals("http-fixture", http.getAppName());
                        assertEquals("127.0.0.1", http.getHost());
                        assertEquals(8080, http.getPort());
                        URIRegisterDTO websocket = uri.getAllValues().get(1);
                        assertEquals("websocket", websocket.getRpcType());
                        assertEquals("wss://", websocket.getProtocol());
                        assertEquals("/websocket", websocket.getContextPath());
                        assertEquals("websocket", websocket.getAppName());
                        assertEquals("127.0.0.2", websocket.getHost());
                        assertEquals(8001, websocket.getPort());
                    });
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testApiRegistrationsUseEachStarterConfiguration(final boolean overrideProtocol) throws Exception {
        ApiBean http = endpoint(RpcTypeEnum.HTTP);
        ApiBean websocket = endpoint(overrideProtocol ? RpcTypeEnum.HTTP : RpcTypeEnum.WEB_SOCKET);
        if (overrideProtocol) {
            websocket.getApiDefinitions().get(0).addProperties("rpcType", RpcTypeEnum.WEB_SOCKET.getName());
        }
        RpcApiBeansExtractor extractor = mock(RpcApiBeansExtractor.class);
        when(extractor.extract(any())).thenReturn(List.of(http, websocket));
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(mock(ShenyuClientRegisterRepository.class));
            mixedStarters().withBean(RpcApiBeansExtractor.class, () -> extractor)
                    .withPropertyValues("shenyu.namespace=blue;green", "shenyu.client.websocket.props[addPrefixed]=true")
                    .run(context -> {
                        assertThat(context).hasNotFailed();
                        if (overrideProtocol) {
                            websocket.addProperties("rpcType", RpcTypeEnum.WEB_SOCKET.getName());
                        }
                        websocket.setStatus(ApiBean.Status.REGISTRABLE_BEAN);
                        context.getBean(MateDataApiRegistrarImpl.class).register(websocket);
                        assertAll(() -> verifyMetadata(publisher), () -> verifyDocs(publisher));
                    });
        }
    }

    private static void verifyMetadata(final ShenyuClientRegisterEventPublisher publisher) {
        ArgumentCaptor<MetaDataRegisterDTO> metadata = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(publisher, times(6)).publishEvent(metadata.capture());
        for (String namespace : List.of("blue", "green")) {
            assertThat(metadata.getAllValues()).filteredOn(event -> namespace.equals(event.getNamespaceId()))
                    .extracting(MetaDataRegisterDTO::getRpcType, MetaDataRegisterDTO::getPath, MetaDataRegisterDTO::getRuleName,
                            MetaDataRegisterDTO::getAppName, MetaDataRegisterDTO::getHost, MetaDataRegisterDTO::getPort, MetaDataRegisterDTO::getAddPrefixed)
                    .containsExactly(tuple("http", "/http/service/read", "/http/service/read", "http-fixture", "127.0.0.1", 8080, false),
                            tuple("websocket", "/websocket/service/read", "/websocket/service/read", "websocket", "127.0.0.2", 8001, true),
                            tuple("websocket", "/websocket/service", "/websocket/service", "websocket", "127.0.0.2", 8001, true));
        }
    }

    private static void verifyDocs(final ShenyuClientRegisterEventPublisher publisher) {
        ArgumentCaptor<ApiDocRegisterDTO> docs = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(publisher, times(2)).publishEvent(docs.capture());
        assertThat(docs.getAllValues()).extracting(ApiDocRegisterDTO::getRpcType, ApiDocRegisterDTO::getApiPath)
                .containsExactly(tuple("http", "/http/service/read"), tuple("websocket", "/websocket/service/read"));
        ApiDocRegisterDTO wsDoc = docs.getAllValues().get(1);
        assertEquals("/websocket", wsDoc.getContextPath());
        assertEquals("/websocket/service/read", GsonUtils.getInstance().toObjectMap(wsDoc.getDocument()).get("operationId"));
        ApiDocRegisterDTO.ApiExt ext = GsonUtils.getInstance().fromJson(wsDoc.getExt(), ApiDocRegisterDTO.ApiExt.class);
        assertEquals("127.0.0.2", ext.getHost());
        assertEquals(8001, ext.getPort());
        assertTrue(ext.isAddPrefixed());
    }

    private static ApiBean endpoint(final RpcTypeEnum rpcType) throws NoSuchMethodException {
        ApiBean bean = new ApiBean(rpcType.getName(), "service", new Object(), "/service");
        bean.addApiDefinition(Object.class.getMethod("toString"), "/read");
        return bean;
    }

    private static ApplicationContextRunner mixedStarters() {
        return new ApplicationContextRunner().withUserConfiguration(ClientRegisterConfiguration.class)
                .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                        ShenyuSpringWebSocketClientConfiguration.class, ShenyuSpringMvcClientConfiguration.class))
                .withPropertyValues("shenyu.register.registerType=http", "shenyu.register.serverLists=http://localhost:9095",
                        "shenyu.client.websocket.props[contextPath]=/websocket", "shenyu.client.websocket.props[appName]=websocket",
                        "shenyu.client.websocket.props[port]=8001",
                        "shenyu.client.http.props[appName]=http-fixture", "shenyu.client.http.props[contextPath]=/http",
                        "shenyu.client.http.props[host]=127.0.0.1", "shenyu.client.http.props[port]=8080", "shenyu.client.http.props[protocol]=https://",
                        "shenyu.client.websocket.props[host]=127.0.0.2", "shenyu.client.websocket.props[protocol]=wss://");
    }

    @Test
    void testExcludedMvcStarterDoesNotRegisterMvcExtractorInOptInMode() {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(mock(ShenyuClientRegisterRepository.class));
            new ApplicationContextRunner()
                    .withUserConfiguration(ClientRegisterConfiguration.class)
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuSpringWebSocketClientConfiguration.class, ShenyuSpringMvcClientInfoRegisterConfiguration.class))
                    .withBean(DisabledMvcController.class)
                    .withPropertyValues("shenyu.register.registerType=http", "shenyu.register.serverLists=http://localhost:9095",
                            "shenyu.client.websocket.props[contextPath]=/websocket", "shenyu.client.websocket.props[appName]=websocket",
                            "shenyu.client.websocket.props[host]=127.0.0.2", "shenyu.client.websocket.props[port]=8001")
                    .run(context -> {
                        assertThat(context).hasNotFailed().doesNotHaveBean(SpringMvcApiBeansExtractor.class);
                        verify(publisher, never()).publishEvent(any());
                    });
        }
    }

    private static ApiBean registrableBean(final RpcTypeEnum rpcType) {
        ApiBean bean = new ApiBean(rpcType.getName(), rpcType.getName(), new Object());
        bean.setStatus(ApiBean.Status.REGISTRABLE_BEAN);
        return bean;
    }

    @Controller
    @RequestMapping("/orders")
    static class DisabledMvcController {

        @RequestMapping("/ping")
        @ShenyuSpringMvcClient("/ping")
        public void ping() {
        }
    }
}
