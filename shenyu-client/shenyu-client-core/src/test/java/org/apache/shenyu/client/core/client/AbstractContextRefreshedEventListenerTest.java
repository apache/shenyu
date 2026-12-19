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

package org.apache.shenyu.client.core.client;

import org.apache.shenyu.client.apidocs.annotations.ApiDoc;
import org.apache.shenyu.client.apidocs.annotations.ApiModule;
import org.apache.shenyu.client.core.constant.ShenyuClientConstants;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.disruptor.executor.RegisterClientConsumerExecutor.RegisterClientExecutorFactory;
import org.apache.shenyu.client.core.disruptor.subcriber.ShenyuClientURIExecutorSubscriber;
import org.apache.shenyu.client.core.exception.ShenyuClientIllegalArgumentException;
import org.apache.shenyu.client.core.shutdown.ShenyuClientShutdownHook;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.ApiHttpMethodEnum;
import org.apache.shenyu.common.enums.ApiSourceEnum;
import org.apache.shenyu.common.enums.ApiStateEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.IpUtils;
import org.apache.shenyu.disruptor.DisruptorProviderManage;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.javatuples.Sextet;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.aop.framework.ProxyFactory;
import org.springframework.context.ApplicationContext;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.core.env.MapPropertySource;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.lang.annotation.Annotation;
import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;
import java.lang.reflect.Method;
import java.net.ServerSocket;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link AbstractContextRefreshedEventListener}.
 */
public final class AbstractContextRefreshedEventListenerTest {

    private static final String CLIENT_NAME = "testClient";

    private static final String APP_NAME = "testApp";

    private static final String CONTEXT_PATH = "testContext";

    private static final String REPAIRED_CONTEXT_PATH = "/testContext";

    private static final String IP_AND_PORT = "127.0.0.1:8080";

    private static final String HOST = "127.0.0.1";

    private static final String PORT = "8080";

    private static final String SUPER_PATH = "/super";

    private static final String PARAMETER_TYPES = "java.lang.String";

    private static final String RPC_EXT = "rpcExt";

    private static final long PUBLISH_TIMEOUT_MILLIS = 5000L;

    private final List<GenericApplicationContext> contexts = new ArrayList<>();

    private ShenyuClientRegisterRepository repository;

    private GenericApplicationContext context;

    @BeforeEach
    public void setUp() {
        repository = mock(ShenyuClientRegisterRepository.class);
        shutdownPublisher();
        context = newContext(null);
    }

    @AfterEach
    public void tearDown() {
        shutdownPublisher();
        contexts.forEach(GenericApplicationContext::close);
        contexts.clear();
    }

    @Test
    public void testMissingClientPropertiesThrows() {
        ShenyuClientConfig clientConfig = new ShenyuClientConfig();
        clientConfig.setClient(new HashMap<>());

        ShenyuClientIllegalArgumentException exception = assertThrows(ShenyuClientIllegalArgumentException.class,
            () -> new TestListener(clientConfig, repository));

        assertTrue(exception.getMessage().contains(CLIENT_NAME));
    }

    @Test
    public void testUnconfiguredClientMapThrowsShenyuException() {
        ShenyuClientConfig clientConfig = new ShenyuClientConfig();

        ShenyuException exception = assertThrows(ShenyuException.class, () -> new TestListener(clientConfig, repository));

        assertTrue(exception.getMessage().contains("key is null or invalid"));
    }

    @Test
    public void testBlankAppNameAndContextPathThrows() {
        Properties props = new Properties();
        props.setProperty(ShenyuClientConstants.IP_PORT, IP_AND_PORT);

        ShenyuClientIllegalArgumentException exception = assertThrows(ShenyuClientIllegalArgumentException.class,
            () -> newListener(props, null));

        assertEquals("client register param must config the appName or contextPath", exception.getMessage());
    }

    @Test
    public void testClientPropertiesAreExposed() {
        TestListener listener = newListener(defaultProps(), null);

        assertEquals(APP_NAME, listener.getAppName());
        assertEquals(REPAIRED_CONTEXT_PATH, listener.getContextPath());
        assertEquals(IP_AND_PORT, listener.getIpAndPort());
        assertEquals(HOST, listener.getHost());
        assertEquals(PORT, listener.getPort());
        assertSame(ShenyuClientRegisterEventPublisher.getInstance(), listener.getPublisher());
        assertTrue(listener.getMetaDataMap().isEmpty());
        assertNull(listener.getContext());
    }

    @Test
    public void testContextPathKeepsExistingPrefix() {
        Properties props = defaultProps();
        props.setProperty(ShenyuClientConstants.CONTEXT_PATH, REPAIRED_CONTEXT_PATH);

        assertEquals(REPAIRED_CONTEXT_PATH, newListener(props, null).getContextPath());
    }

    @Test
    public void testBlankPortFallsBackToMinusOne() {
        Properties props = defaultProps();
        props.remove(ShenyuClientConstants.PORT);

        assertEquals("-1", newListener(props, null).getPort());
    }

    @Test
    public void testIncompleteHostIsResolved() {
        Properties props = defaultProps();
        props.setProperty(ShenyuClientConstants.HOST, "incomplete-host");

        String resolvedHost = newListener(props, null).getHost();
        assertNotNull(resolvedHost);
        assertFalse(resolvedHost.isEmpty());
        assertNotEquals("incomplete-host", resolvedHost);
        assertEquals(IpUtils.getHost("incomplete-host"), resolvedHost);
    }

    @Test
    public void testDefaultNamespaceWhenNamespaceIsBlank() {
        TestListener listener = newListener(defaultProps(), "  ");

        assertEquals(Collections.singletonList(Constants.SYS_DEFAULT_NAMESPACE_ID), listener.getNamespace());
    }

    @Test
    public void testNamespacesAreSplitBySeparator() {
        TestListener listener = newListener(defaultProps(), "ns1;ns2");

        assertEquals(Arrays.asList("ns1", "ns2"), listener.getNamespace());
    }

    @Test
    public void testEmptyBeansSkipRegistration() {
        TestListener listener = newListener(defaultProps(), null);

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertTrue(listener.metaDataPaths.isEmpty());
        assertTrue(listener.uriNamespaceIds.isEmpty());
        assertTrue(listener.getMetaDataMap().isEmpty());
        assertSame(context, listener.getContext());
        verify(repository, never()).persistInterface(any(MetaDataRegisterDTO.class));
    }

    @Test
    public void testRegistrationRunsAfterEmptyEvent() {
        TestListener listener = newListener(defaultProps(), null);
        listener.onApplicationEvent(new ContextRefreshedEvent(context));
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(1, listener.metaDataPaths.size());
    }

    @Test
    public void testSecondEventIsIgnored() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));
        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(1, listener.metaDataPaths.size());
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS).times(1)).persistInterface(any(MetaDataRegisterDTO.class));
    }

    @Test
    public void testMarkRegisteredOnlyOnce() {
        TestListener listener = newListener(defaultProps(), null);

        assertTrue(listener.markRegistered());
        assertFalse(listener.markRegistered());
    }

    @Test
    public void testIsDiscoveryLocalMode() {
        TestListener listener = newListener(defaultProps(), null);

        assertTrue(listener.isDiscoveryLocalMode(context));
        assertFalse(listener.isDiscoveryLocalMode(newContext("nacos")));
    }

    @Test
    public void testLocalDiscoveryModeBuildsUriForEveryNamespace() {
        TestListener listener = newListener(defaultProps(), "ns1;ns2");
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(Arrays.asList("ns1", "ns2"), listener.uriNamespaceIds);
        assertEquals(2, listener.uriBeans.size());
        assertSame(listener.beans, listener.uriBeans.get(0));
    }

    @Test
    public void testRegistryDiscoveryModeSkipsUriRegistration() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(newContext("nacos")));

        assertTrue(listener.uriNamespaceIds.isEmpty());
        assertEquals(1, listener.metaDataPaths.size());
    }

    @Test
    public void testNonNullUriRegisterDtoIsPublished() throws IOException {
        try (ServerSocket serverSocket = new ServerSocket(0)) {
            TestListener listener = newListener(defaultProps(), null);
            listener.uriRegisterDTO = uriRegisterDto(serverSocket.getLocalPort());
            listener.beans.put("methodController", new MethodController());
            ShenyuClientShutdownHook.set(repository, safeShutdownHookProps());

            assertDoesNotThrow(() -> listener.onApplicationEvent(new ContextRefreshedEvent(context)));

            assertEquals(1, listener.uriNamespaceIds.size());
            verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistURI(any(URIRegisterDTO.class));
        }
    }

    @Test
    public void testClassLevelWildcardPathRegistersClassMetadata() {
        TestListener listener = newListener(defaultProps(), null);
        listener.superPath = "/super/**";
        listener.beans.put("wildcardController", new WildcardController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(1, listener.metaDataPaths.size());
        assertEquals("/testContext/super/**", listener.metaDataPaths.get(0));
        assertTrue(listener.getMetaDataMap().isEmpty());
        ArgumentCaptor<MetaDataRegisterDTO> captor = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistInterface(captor.capture());
        assertEquals("/testContext/super/**", captor.getValue().getPath());
        assertNull(captor.getValue().getMethodName());
    }

    @Test
    public void testMethodLevelAnnotationRegistersAnnotatedMethods() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(1, listener.metaDataPaths.size());
        assertEquals("/super/annotatedMethod", listener.metaDataPaths.get(0));
        assertEquals(1, listener.getMetaDataMap().size());
        ArgumentCaptor<MetaDataRegisterDTO> captor = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistInterface(captor.capture());
        assertEquals("/super/annotatedMethod", captor.getValue().getPath());
        assertEquals("annotatedMethod", captor.getValue().getMethodName());
    }

    @Test
    public void testMetadataIsBuiltForEveryNamespace() {
        TestListener listener = newListener(defaultProps(), "ns1;ns2");
        listener.beans.put("methodController", new MethodController());

        listener.onApplicationEvent(new ContextRefreshedEvent(context));

        assertEquals(Arrays.asList("ns1", "ns2"), listener.metaDataNamespaceIds);
        assertEquals(1, listener.getMetaDataMap().size());
        assertEquals("ns2", listener.getMetaDataMap().values().iterator().next().getNamespaceId());
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS).times(2)).persistInterface(any(MetaDataRegisterDTO.class));
    }

    @Test
    public void testAopProxyBeanIsResolvedToTargetClass() {
        TestListener listener = newListener(defaultProps(), null);
        Object proxy = cglibProxy(new ApiDocController());
        listener.beans.put("apiDocController", proxy);
        listener.sextet = sextet();
        GenericApplicationContext applicationContext = newContext(null);
        applicationContext.getBeanFactory().registerSingleton("apiDocProxy", proxy);

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertEquals(1, listener.metaDataPaths.size());
        assertEquals("/super/documented", listener.metaDataPaths.get(0));
        ArgumentCaptor<ApiDocRegisterDTO> captor = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistApiDoc(captor.capture());
        assertEquals("/testContext/super/doc", captor.getValue().getApiPath());
    }

    @Test
    public void testApiDocIsGeneratedForAnnotatedModule() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("apiDocController", new ApiDocController());
        listener.sextet = sextet();

        listener.onApplicationEvent(new ContextRefreshedEvent(contextWithApiDocBeans()));

        assertEquals(Collections.singletonList("documented"), listener.sextetMethods);
        assertTrue(listener.joinedPaths.contains("/testContext/super/doc"));
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS).times(1)).persistApiDoc(any(ApiDocRegisterDTO.class));
    }

    @Test
    public void testPublishedApiDocRegisterDto() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("apiDocController", new ApiDocController());
        listener.sextet = sextet();

        listener.onApplicationEvent(new ContextRefreshedEvent(contextWithApiDocBeans()));

        ArgumentCaptor<ApiDocRegisterDTO> captor = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistApiDoc(captor.capture());
        ApiDocRegisterDTO dto = captor.getValue();
        assertEquals("/testContext/super/doc", dto.getApiPath());
        assertEquals(REPAIRED_CONTEXT_PATH, dto.getContextPath());
        assertEquals(ApiHttpMethodEnum.GET.getValue(), dto.getHttpMethod());
        assertEquals("application/json", dto.getConsume());
        assertEquals("application/json", dto.getProduce());
        assertEquals(RpcTypeEnum.HTTP.getName(), dto.getRpcType());
        assertEquals("V0.01", dto.getVersion());
        assertEquals("doc desc", dto.getApiDesc());
        assertEquals(Arrays.asList("tag1", "tag2"), dto.getTags());
        assertEquals(ApiSourceEnum.ANNOTATION_GENERATION.getValue(), dto.getApiSource());
        assertEquals(Integer.valueOf(ApiStateEnum.UNPUBLISHED.getState()), dto.getState());
        assertEquals("admin", dto.getApiOwner());
        assertEquals(EventType.REGISTER, dto.getEventType());
        assertTrue(dto.getExt().contains("\"host\":\"127.0.0.1\""));
        assertTrue(dto.getExt().contains("\"port\":8080"));
        assertTrue(dto.getExt().contains("\"serviceName\":\"ApiDocController\""));
        assertTrue(dto.getExt().contains("\"methodName\":\"documented\""));
        assertTrue(dto.getExt().contains("\"parameterTypes\":\"java.lang.String\""));
        assertTrue(dto.getExt().contains("\"rpcExt\":\"rpcExt\""));
        assertTrue(dto.getDocument().contains("/testContext/super/doc"));
    }

    @Test
    public void testApiDocWildcardSuperPathDropsWildcardSegment() {
        TestListener listener = newListener(defaultProps(), null);
        listener.superPath = "/super/**";
        listener.beans.put("apiDocController", new ApiDocController());
        listener.sextet = sextet();

        listener.onApplicationEvent(new ContextRefreshedEvent(contextWithApiDocBeans()));

        ArgumentCaptor<ApiDocRegisterDTO> captor = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistApiDoc(captor.capture());
        assertEquals("/testContext/super/doc", captor.getValue().getApiPath());
    }

    @Test
    public void testApiDocWildcardSuperPathWithoutSeparatorKeepsNoPrefix() {
        TestListener listener = newListener(defaultProps(), null);
        listener.superPath = "**";
        listener.beans.put("apiDocController", new ApiDocController());
        listener.sextet = sextet();

        listener.onApplicationEvent(new ContextRefreshedEvent(contextWithApiDocBeans()));

        ArgumentCaptor<ApiDocRegisterDTO> captor = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistApiDoc(captor.capture());
        assertEquals("/testContext/doc", captor.getValue().getApiPath());
    }

    @Test
    public void testApiDocWithoutRegisteredMetadataUsesEmptyExt() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("methodController", new MethodController());
        listener.sextet = sextet();
        GenericApplicationContext applicationContext = newContext(null);
        applicationContext.getBeanFactory().registerSingleton("apiDocOnlyController", new ApiDocOnlyController());

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        ArgumentCaptor<ApiDocRegisterDTO> captor = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistApiDoc(captor.capture());
        assertEquals("{}", captor.getValue().getExt());
    }

    @Test
    public void testApiDocWithoutSextetProducesNoDocument() {
        TestListener listener = newListener(defaultProps(), null);
        listener.beans.put("apiDocController", new ApiDocController());

        listener.onApplicationEvent(new ContextRefreshedEvent(contextWithApiDocBeans()));

        assertEquals(Collections.singletonList("documented"), listener.sextetMethods);
        assertFalse(listener.joinedPaths.contains("/testContext/super/doc"));
        verify(repository, never()).persistApiDoc(any(ApiDocRegisterDTO.class));
    }

    @Test
    public void testPublishUriRegisterIfDiscoveryLocal() {
        TestListener listener = newListener(defaultProps(), null);

        listener.publishUriRegisterIfDiscoveryLocal(context, "ns1");

        assertEquals(Collections.singletonList("ns1"), listener.uriNamespaceIds);
        assertTrue(listener.uriBeans.get(0).isEmpty());
        verify(repository, never()).persistURI(any(URIRegisterDTO.class));
    }

    @Test
    public void testPublishUriRegisterIfDiscoveryLocalPublishesDto() throws IOException {
        try (ServerSocket serverSocket = new ServerSocket(0)) {
            TestListener listener = newListener(defaultProps(), null);
            listener.uriRegisterDTO = uriRegisterDto(serverSocket.getLocalPort());
            ShenyuClientShutdownHook.set(repository, safeShutdownHookProps());

            listener.publishUriRegisterIfDiscoveryLocal(context, "ns1");

            assertEquals(Collections.singletonList("ns1"), listener.uriNamespaceIds);
            verify(repository, timeout(PUBLISH_TIMEOUT_MILLIS)).persistURI(any(URIRegisterDTO.class));
        }
    }

    @Test
    public void testPublishUriRegisterIsSkippedForRegistryDiscovery() {
        TestListener listener = newListener(defaultProps(), null);

        listener.publishUriRegisterIfDiscoveryLocal(newContext("nacos"), "ns1");

        assertTrue(listener.uriNamespaceIds.isEmpty());
    }

    private TestListener newListener(final Properties props, final String namespace) {
        ShenyuClientConfig clientConfig = new ShenyuClientConfig();
        Map<String, ShenyuClientConfig.ClientPropertiesConfig> client = new HashMap<>();
        ShenyuClientConfig.ClientPropertiesConfig clientPropertiesConfig = new ShenyuClientConfig.ClientPropertiesConfig();
        clientPropertiesConfig.setProps(props);
        client.put(CLIENT_NAME, clientPropertiesConfig);
        clientConfig.setClient(client);
        clientConfig.setNamespace(namespace);
        return new TestListener(clientConfig, repository);
    }

    private static void shutdownPublisher() {
        ShenyuClientRegisterEventPublisher publisher = ShenyuClientRegisterEventPublisher.getInstance();
        DisruptorProviderManage<DataTypeParent> providerManage = publisher.getProviderManage();
        if (Objects.nonNull(providerManage)) {
            Object consumerFactory = ReflectionTestUtils.getField(providerManage, "consumerFactory");
            if (consumerFactory instanceof RegisterClientExecutorFactory) {
                ((RegisterClientExecutorFactory<?>) consumerFactory).getSubscribers().stream()
                        .filter(ShenyuClientURIExecutorSubscriber.class::isInstance)
                        .map(ShenyuClientURIExecutorSubscriber.class::cast)
                        .forEach(ShenyuClientURIExecutorSubscriber::shutdown);
            }
            if (Objects.nonNull(providerManage.getProvider())) {
                providerManage.getProvider().shutdown();
            }
        }
        ReflectionTestUtils.setField(publisher, "providerManage", null);
    }

    private static Properties safeShutdownHookProps() {
        Properties properties = new Properties();
        properties.setProperty("applicationShutdownHooksClassName", "org.apache.shenyu.InvalidApplicationShutdownHooks");
        return properties;
    }

    private static Properties defaultProps() {
        Properties props = new Properties();
        props.setProperty(ShenyuClientConstants.APP_NAME, APP_NAME);
        props.setProperty(ShenyuClientConstants.CONTEXT_PATH, CONTEXT_PATH);
        props.setProperty(ShenyuClientConstants.IP_PORT, IP_AND_PORT);
        props.setProperty(ShenyuClientConstants.HOST, HOST);
        props.setProperty(ShenyuClientConstants.PORT, PORT);
        return props;
    }

    private static URIRegisterDTO uriRegisterDto(final int port) {
        return URIRegisterDTO.builder()
                .host(HOST)
                .port(port)
                .contextPath(REPAIRED_CONTEXT_PATH)
                .rpcType(RpcTypeEnum.HTTP.getName())
                .build();
    }

    private static Sextet<String[], String, String, ApiHttpMethodEnum[], RpcTypeEnum, String> sextet() {
        return Sextet.with(new String[]{"/doc"}, "application/json", "application/json",
                new ApiHttpMethodEnum[]{ApiHttpMethodEnum.GET}, RpcTypeEnum.HTTP, "V0.01");
    }

    private static Object cglibProxy(final Object target) {
        ProxyFactory proxyFactory = new ProxyFactory(target);
        proxyFactory.setProxyTargetClass(true);
        return proxyFactory.getProxy();
    }

    private GenericApplicationContext newContext(final String discoveryType) {
        GenericApplicationContext applicationContext = new GenericApplicationContext();
        if (Objects.nonNull(discoveryType)) {
            Map<String, Object> properties = new HashMap<>();
            properties.put("shenyu.discovery.type", discoveryType);
            applicationContext.getEnvironment().getPropertySources()
                    .addFirst(new MapPropertySource("discoveryType", properties));
        }
        applicationContext.refresh();
        contexts.add(applicationContext);
        return applicationContext;
    }

    private GenericApplicationContext contextWithApiDocBeans() {
        GenericApplicationContext applicationContext = newContext(null);
        applicationContext.getBeanFactory().registerSingleton("apiDocController", new ApiDocController());
        applicationContext.getBeanFactory().registerSingleton("disabledApiDocController", new DisabledApiDocController());
        applicationContext.getBeanFactory().registerSingleton("plainApiDocController", new PlainApiDocController());
        return applicationContext;
    }

    @Retention(RetentionPolicy.RUNTIME)
    @Target({ElementType.TYPE, ElementType.METHOD})
    private @interface TestClient {
    }

    @TestClient
    private static final class WildcardController {

        @TestClient
        void annotatedMethod() {
        }

        void plainMethod() {
        }
    }

    private static final class MethodController {

        @TestClient
        void annotatedMethod() {
        }

        void plainMethod() {
        }
    }

    @TestClient
    @ApiModule("docModule")
    static class ApiDocController {

        @TestClient
        @ApiDoc(desc = "doc desc", tags = {"tag1", "tag2"})
        void documented() {
        }

        @ApiDoc(desc = "skipped", generated = false)
        void skipped() {
        }
    }

    @TestClient
    @ApiModule("docOnlyModule")
    private static final class ApiDocOnlyController {

        @ApiDoc(desc = "doc only")
        void docOnly() {
        }
    }

    @ApiModule(value = "disabledModule", generated = false)
    private static final class DisabledApiDocController {

        @ApiDoc(desc = "disabled")
        void documented() {
        }
    }

    @ApiModule("plainModule")
    private static final class PlainApiDocController {

        @ApiDoc(desc = "no client annotation")
        void documented() {
        }
    }

    private static final class TestListener extends AbstractContextRefreshedEventListener<Object, TestClient> {

        private final Map<String, Object> beans = new LinkedHashMap<>();

        private final List<String> uriNamespaceIds = new ArrayList<>();

        private final List<Map<String, Object>> uriBeans = new ArrayList<>();

        private final List<String> metaDataNamespaceIds = new ArrayList<>();

        private final List<String> metaDataPaths = new ArrayList<>();

        private final List<String> joinedPaths = new ArrayList<>();

        private final List<String> sextetMethods = new ArrayList<>();

        private URIRegisterDTO uriRegisterDTO;

        private String superPath = SUPER_PATH;

        private Sextet<String[], String, String, ApiHttpMethodEnum[], RpcTypeEnum, String> sextet;

        private TestListener(final ShenyuClientConfig clientConfig, final ShenyuClientRegisterRepository registerRepository) {
            super(clientConfig, registerRepository);
        }

        @Override
        protected Map<String, Object> getBeans(final ApplicationContext applicationContext) {
            return beans;
        }

        @Override
        protected URIRegisterDTO buildURIRegisterDTO(final ApplicationContext applicationContext,
                                                     final Map<String, Object> supportBeans,
                                                     final String namespaceId) {
            uriNamespaceIds.add(namespaceId);
            uriBeans.add(supportBeans);
            return uriRegisterDTO;
        }

        @Override
        protected String getClientName() {
            return CLIENT_NAME;
        }

        @Override
        protected Class<TestClient> getAnnotationType() {
            return TestClient.class;
        }

        @Override
        protected String buildApiSuperPath(final Class<?> clazz, final TestClient beanShenyuClient) {
            return superPath;
        }

        @Override
        protected String buildApiPath(final Method method, final String superPath, final TestClient methodShenyuClient) {
            return pathJoin(superPath, method.getName());
        }

        @Override
        protected MetaDataRegisterDTO buildMetaDataDTO(final Object bean, final TestClient shenyuClient, final String path,
                                                       final Class<?> clazz, final Method method, final String namespaceId) {
            metaDataPaths.add(path);
            metaDataNamespaceIds.add(namespaceId);
            return MetaDataRegisterDTO.builder()
                    .path(path)
                    .namespaceId(namespaceId)
                    .serviceName(clazz.getSimpleName())
                    .methodName(Objects.isNull(method) ? null : method.getName())
                    .parameterTypes(PARAMETER_TYPES)
                    .rpcExt(RPC_EXT)
                    .build();
        }

        @Override
        protected Sextet<String[], String, String, ApiHttpMethodEnum[], RpcTypeEnum, String> buildApiDocSextet(
                final Method method, final Annotation annotation, final Map<String, Object> supportBeans) {
            sextetMethods.add(method.getName());
            return sextet;
        }

        @Override
        protected String pathJoin(final String... path) {
            String joined = super.pathJoin(path);
            joinedPaths.add(joined);
            return joined;
        }
    }
}
