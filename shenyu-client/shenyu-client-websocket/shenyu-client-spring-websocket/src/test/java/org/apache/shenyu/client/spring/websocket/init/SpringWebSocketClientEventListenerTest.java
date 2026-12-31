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

package org.apache.shenyu.client.spring.websocket.init;

import org.apache.shenyu.client.core.constant.ShenyuClientConstants;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.utils.PortUtils;
import org.apache.shenyu.client.spring.websocket.annotation.ShenyuServerEndpoint;
import org.apache.shenyu.client.spring.websocket.annotation.ShenyuSpringWebSocketClient;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.PropertiesConfig;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.config.ShenyuClientConfig.ClientPropertiesConfig;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.beans.factory.support.DefaultListableBeanFactory;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.core.env.Environment;
import org.springframework.util.ReflectionUtils;

import java.lang.annotation.Annotation;
import java.lang.reflect.Method;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test for {@link SpringWebSocketClientEventListener}.
 */
@ExtendWith(MockitoExtension.class)
public class SpringWebSocketClientEventListenerTest {

    private static final String SUPER_PATH = "/superPath";

    @Mock
    private PropertiesConfig propertiesConfig;

    @Mock
    private ShenyuClientRegisterRepository registerRepository;

    @Mock
    private ShenyuClientRegisterEventPublisher publisher;

    @Mock
    private ApplicationContext applicationContext;

    @Mock
    private Environment environment;

    @Mock
    private SpringWebSocketClientEventListener eventListener;

    @Mock
    private ShenyuSpringWebSocketClient annotation;

    @Mock
    private MockClass mockClass;

    @BeforeEach
    public void setUp() {
        eventListener = buildEventListener(false);
    }

    @Test
    public void testBuildApiDocSextet() throws NoSuchMethodException {
        Method method = MockClass.class.getDeclaredMethod("mockMethod");
        ReflectionUtils.makeAccessible(method);
        assertNull(eventListener.buildApiDocSextet(method, mock(Annotation.class), Collections.emptyMap()));
    }

    @Test
    public void testGetBeans() {
        Map<String, Object> beans = eventListener.getBeans(applicationContext);
        assertNotNull(beans);
        verify(publisher, never()).publishEvent(any());
    }

    @Test
    void registersEndpointsOnceAcrossRepeatedRefreshEvents() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        DefaultListableBeanFactory beanFactory = new DefaultListableBeanFactory();
        beanFactory.setAllowBeanDefinitionOverriding(false);
        ShenyuServerEndpointerExporter exporter = mock(ShenyuServerEndpointerExporter.class);
        when(context.getAutowireCapableBeanFactory()).thenReturn(beanFactory);
        when(context.getBean(ShenyuServerEndpointerExporter.class)).thenReturn(exporter);
        when(context.getBeansWithAnnotation(ShenyuServerEndpoint.class)).thenReturn(Collections.singletonMap("endpoint", new MockClass()));
        ContextRefreshedEvent event = new ContextRefreshedEvent(context);

        eventListener.onApplicationEvent(event);
        eventListener.onApplicationEvent(event);

        verify(exporter).registerEndpoint(MockClass.class);
        assertEquals(1, beanFactory.getBeanDefinitionCount());
    }

    @Test
    void emptyParentContextDoesNotConsumeEndpointRegistrationGuard() {
        eventListener.getBeans(applicationContext);
        ConfigurableApplicationContext child = mock(ConfigurableApplicationContext.class);
        DefaultListableBeanFactory beanFactory = new DefaultListableBeanFactory();
        beanFactory.setAllowBeanDefinitionOverriding(false);
        ShenyuServerEndpointerExporter exporter = mock(ShenyuServerEndpointerExporter.class);
        when(child.getAutowireCapableBeanFactory()).thenReturn(beanFactory);
        when(child.getBean(ShenyuServerEndpointerExporter.class)).thenReturn(exporter);
        when(child.getBeansWithAnnotation(ShenyuServerEndpoint.class)).thenReturn(Collections.singletonMap("endpoint", new MockClass()));

        eventListener.getBeans(child);
        eventListener.getBeans(child);

        verify(exporter).registerEndpoint(MockClass.class);
    }

    @Test
    public void testBuildURIRegisterDTO() {
        URIRegisterDTO uriRegisterDTO = eventListener.buildURIRegisterDTO(applicationContext, Collections.emptyMap(), Constants.SYS_DEFAULT_NAMESPACE_ID);
        assertNotNull(uriRegisterDTO);
        assertEquals("/contextPath", uriRegisterDTO.getContextPath());
        assertEquals("appName", uriRegisterDTO.getAppName());
        assertEquals("127.0.0.1", uriRegisterDTO.getHost());
        assertEquals(8080, uriRegisterDTO.getPort());
    }

    @Test
    public void testHandle() {
        eventListener.handle("mock", mockClass);
    }

    @ParameterizedTest
    @MethodSource("metadataRegistrationCases")
    void testHandlePreservesRegisterMetaData(final Object bean, final boolean registerMetaData) {
        try (MockedStatic<ShenyuClientRegisterEventPublisher> publisherMockedStatic = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            publisherMockedStatic.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            SpringWebSocketClientEventListener listener = buildEventListener(false);

            listener.handle("endpoint", bean);

            ArgumentCaptor<MetaDataRegisterDTO> captor = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
            verify(publisher, atLeastOnce()).publishEvent(captor.capture());
            for (MetaDataRegisterDTO metadata : captor.getAllValues()) {
                assertEquals(registerMetaData, metadata.isRegisterMetaData());
                assertEquals(RpcTypeEnum.WEB_SOCKET.getName(), metadata.getRpcType());
                assertEquals("/contextPath", metadata.getContextPath());
                assertEquals("127.0.0.1", metadata.getHost());
            }
        }
    }

    private static Stream<Arguments> metadataRegistrationCases() {
        return Stream.of(
                Arguments.of(new MockClass(), false),
                Arguments.of(new MetadataEnabledClient(), true),
                Arguments.of(new MetadataDisabledClient(), false),
                Arguments.of(new DefaultEndpoint(), false),
                Arguments.of(new MetadataEnabledEndpoint(), true),
                Arguments.of(new MetadataDisabledEndpoint(), false));
    }

    @Test
    public void testBuildApiSuperPath() {
        String annotationPath = "/path";
        when(annotation.path()).thenReturn(annotationPath);
        String path = eventListener.buildApiSuperPath(MockClass.class, annotation);
        assertNotNull(path);
        assertEquals(annotationPath, path);
    }

    @Test
    public void testHandleClass() {
        Class<MockClass> clazz = MockClass.class;
        eventListener.handleClass(clazz, mockClass, annotation, SUPER_PATH);
    }

    @Test
    public void testHandleMethod() throws NoSuchMethodException {
        Method method = mockClass.getClass().getMethod("mockMethod");
        eventListener.handleMethod(mockClass, MockClass.class, annotation, method, SUPER_PATH);
    }

    @Test
    public void testGetAnnotationType() {
        Class<ShenyuSpringWebSocketClient> annotationType = eventListener.getAnnotationType();
        assertEquals(annotationType, ShenyuSpringWebSocketClient.class);
    }

    @Test
    public void testBuildApiPath() throws NoSuchMethodException {
        Method method = mockClass.getClass().getMethod("mockMethod");
        String apiPath = eventListener.buildApiPath(method, SUPER_PATH, annotation);
        assertNotNull(apiPath);
    }

    @Test
    public void testBuildMetaDataDTO() throws NoSuchMethodException {
        Method method = mockClass.getClass().getMethod("mockMethod");
        MetaDataRegisterDTO metaDataRegisterDTO = eventListener.buildMetaDataDTO(mockClass, annotation, SUPER_PATH, MockClass.class, method, Constants.SYS_DEFAULT_NAMESPACE_ID);
        assertNotNull(metaDataRegisterDTO);
        assertEquals("127.0.0.1", metaDataRegisterDTO.getHost());
    }

    @Test
    public void testBuildMetaDataDTOShouldRespectEnabledAttribute() throws NoSuchMethodException {
        Method method = MockClass.class.getDeclaredMethod("mockMethod");
        ShenyuSpringWebSocketClient enabledClient = AnnotatedElementUtils.findMergedAnnotation(MockClass.class, ShenyuSpringWebSocketClient.class);
        ShenyuSpringWebSocketClient disabledClient = AnnotatedElementUtils.findMergedAnnotation(DisabledMockClass.class, ShenyuSpringWebSocketClient.class);
        MetaDataRegisterDTO enabledMetaData = eventListener.buildMetaDataDTO(mockClass, enabledClient, SUPER_PATH, MockClass.class, method, Constants.SYS_DEFAULT_NAMESPACE_ID);
        MetaDataRegisterDTO disabledMetaData = eventListener.buildMetaDataDTO(mockClass, disabledClient, SUPER_PATH, DisabledMockClass.class, method, Constants.SYS_DEFAULT_NAMESPACE_ID);
        assertTrue(enabledMetaData.isEnabled());
        assertFalse(disabledMetaData.isEnabled());
    }

    @Test
    public void testGetPort() {
        String port = eventListener.getPort();
        assertNotNull(port);
        assertEquals(port, "8080");
    }

    @Test
    public void testPortDiscoveryFailureIsReportedOnceWithoutClientSpecificHint() {
        try (MockedStatic<ShenyuClientRegisterEventPublisher> publisherMockedStatic = mockStatic(ShenyuClientRegisterEventPublisher.class);
             MockedStatic<PortUtils> portUtilsMockedStatic = mockStatic(PortUtils.class)) {
            publisherMockedStatic.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            when(applicationContext.getEnvironment()).thenReturn(environment);
            when(environment.getProperty("shenyu.discovery.type", ShenyuClientConstants.DISCOVERY_LOCAL_MODE)).thenReturn("local");
            portUtilsMockedStatic.when(() -> PortUtils.findPort(applicationContext))
                    .thenThrow(new ShenyuException("can not find port automatically, please configure the advertised port in the client configuration"));
            SpringWebSocketClientEventListener listener = buildEventListener(true, null);
            final ShenyuException e = assertThrows(ShenyuException.class,
                    () -> listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext)));
            assertEquals("can not find port automatically, please configure the advertised port in the client configuration",
                    e.getMessage());
        }
    }

    @Test
    public void testOnApplicationEventFullModeShouldRegisterOnce() {
        try (MockedStatic<ShenyuClientRegisterEventPublisher> publisherMockedStatic = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            ShenyuClientRegisterEventPublisher mockPublisher = mock(ShenyuClientRegisterEventPublisher.class);
            publisherMockedStatic.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mockPublisher);
            SpringWebSocketClientEventListener fullModeEventListener = buildEventListener(true);
            // non-local discovery: metadata published, no URIRegisterDTO
            when(applicationContext.getEnvironment()).thenReturn(environment);
            when(environment.getProperty("shenyu.discovery.type", ShenyuClientConstants.DISCOVERY_LOCAL_MODE)).thenReturn("nacos");
            ContextRefreshedEvent event = new ContextRefreshedEvent(applicationContext);
            fullModeEventListener.onApplicationEvent(event);
            fullModeEventListener.onApplicationEvent(event);
            verify(mockPublisher, times(1)).start(any());
            ArgumentCaptor<MetaDataRegisterDTO> metadataCaptor = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
            verify(mockPublisher).publishEvent(metadataCaptor.capture());
            verify(mockPublisher, never()).publishEvent(any(URIRegisterDTO.class));
            assertEquals("/contextPath", metadataCaptor.getValue().getContextPath());
            assertEquals("appName", metadataCaptor.getValue().getAppName());
            assertEquals(RpcTypeEnum.WEB_SOCKET.getName(), metadataCaptor.getValue().getRpcType());
            // The isFull metadata path must be contextPath + "/**": admin derives the websocket
            // rule pathPattern from this value, and an exact path would leave every endpoint
            // below the context path unmatched at the gateway (issue #8372).
            assertEquals("/contextPath/**", metadataCaptor.getValue().getPath());
            assertEquals("/contextPath", metadataCaptor.getValue().getRuleName());
            assertEquals("127.0.0.1", metadataCaptor.getValue().getHost());
            assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, metadataCaptor.getValue().getNamespaceId());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"local", "nacos"})
    void testIsFullUriRegistrationFollowsDiscoveryMode(final String discoveryType) {
        try (MockedStatic<ShenyuClientRegisterEventPublisher> publisherMockedStatic = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            ShenyuClientRegisterEventPublisher mockPublisher = mock(ShenyuClientRegisterEventPublisher.class);
            publisherMockedStatic.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mockPublisher);
            when(applicationContext.getEnvironment()).thenReturn(environment);
            when(environment.getProperty("shenyu.discovery.type", ShenyuClientConstants.DISCOVERY_LOCAL_MODE)).thenReturn(discoveryType);
            SpringWebSocketClientEventListener fullModeEventListener = buildEventListener(true);
            fullModeEventListener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));
            // metadata is always published in full mode
            verify(mockPublisher, times(1)).publishEvent(any(MetaDataRegisterDTO.class));
            // URI payload only in local discovery mode
            verify(mockPublisher, times("local".equals(discoveryType) ? 1 : 0)).publishEvent(any(URIRegisterDTO.class));
        }
    }

    private SpringWebSocketClientEventListener buildEventListener(final boolean full) {
        return buildEventListener(full, "8080");
    }

    private SpringWebSocketClientEventListener buildEventListener(final boolean full, final String port) {
        Properties properties = new Properties();
        properties.setProperty("appName", "appName");
        properties.setProperty("contextPath", "contextPath");
        if (Objects.nonNull(port)) {
            properties.setProperty(ShenyuClientConstants.PORT, port);
            properties.setProperty(ShenyuClientConstants.IP_PORT, "127.0.0.1:" + port);
        }
        properties.setProperty(ShenyuClientConstants.HOST, "127.0.0.1");
        properties.setProperty(ShenyuClientConstants.IS_FULL, String.valueOf(full));
        properties.setProperty(ShenyuClientConstants.DISCOVERY_LOCAL_MODE_KEY, Boolean.TRUE.toString());

        ShenyuClientConfig clientConfig = mock(ShenyuClientConfig.class);
        Map<String, ClientPropertiesConfig> client = new HashMap<>();
        ClientPropertiesConfig clientPropertiesConfig = new ClientPropertiesConfig();
        clientPropertiesConfig.setProps(properties);
        client.put(RpcTypeEnum.WEB_SOCKET.getName(), clientPropertiesConfig);
        when(clientConfig.getClient()).thenReturn(client);
        return new SpringWebSocketClientEventListener(clientConfig, registerRepository);
    }

    /**
     * class for mock.
     */
    @ShenyuSpringWebSocketClient
    private static class MockClass {
        public void mockMethod() {
        }
    }

    /**
     * class for mock with the enabled attribute set to false.
     */
    @ShenyuSpringWebSocketClient(enabled = false)
    private static class DisabledMockClass {
        public void mockMethod() {
        }
    }

    @ShenyuSpringWebSocketClient(registerMetaData = true)
    private static class MetadataEnabledClient {
        public void onMessage() {
        }
    }

    @ShenyuSpringWebSocketClient(registerMetaData = false)
    private static class MetadataDisabledClient {
        public void onMessage() {
        }
    }

    @ShenyuServerEndpoint("/default")
    private static class DefaultEndpoint {
        public void onMessage() {
        }
    }

    @ShenyuServerEndpoint(value = "/enabled", registerMetaData = true)
    private static class MetadataEnabledEndpoint {
        public void onMessage() {
        }
    }

    @ShenyuServerEndpoint(value = "/disabled", registerMetaData = false)
    private static class MetadataDisabledEndpoint {
        public void onMessage() {
        }
    }

}
