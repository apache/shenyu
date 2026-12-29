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

package org.apache.shenyu.springboot.starter.plugin.httpclient;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.Collections;
import java.util.Objects;

import io.micrometer.core.instrument.Metrics;

import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.httpclient.config.HttpClientProperties;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Answers;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.jupiter.params.provider.NullSource;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.web.server.autoconfigure.ServerProperties;
import org.springframework.boot.test.context.FilteredClassLoader;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.boot.test.system.CapturedOutput;
import org.springframework.boot.test.system.OutputCaptureExtension;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.NestedExceptionUtils;
import org.springframework.core.env.MapPropertySource;

import reactor.netty.http.client.HttpClient;
import reactor.netty.resources.ConnectionProvider;
import reactor.netty.resources.ConnectionProvider.Builder;

/**
 * Test case for {@link HttpClientPluginConfiguration}.
 */
@Configuration
@EnableConfigurationProperties
public class HttpClientPluginConfigurationTest {

    private ApplicationContextRunner applicationContextRunner;

    @BeforeEach
    public void before() {
        applicationContextRunner = new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(HttpClientPluginConfiguration.class))
                .withBean(HttpClientPluginConfigurationTest.class)
                .withBean(ServerProperties.class);
    }

    @ParameterizedTest
    @ValueSource(strings = {"max-pending-acquires", "pending-acquire-max-count"})
    public void testHttpClientProperties(final String queueProperty) {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.connectTimeout=3",
                        "shenyu.httpclient.responseTimeout=0",
                        "shenyu.httpclient.pool.name=proxy",
                        "shenyu.httpclient.pool.maxConnections=1",
                        "shenyu.httpclient.pool.acquireTimeout=45000",
                        "shenyu.httpclient.pool." + queueProperty + "=7",
                        "shenyu.httpclient.proxy.host=http://localhost",
                        "shenyu.httpclient.proxy.port=18848",
                        "shenyu.httpclient.proxy.username=itmiwang",
                        "shenyu.httpclient.proxy.password=itmiwang",
                        "shenyu.httpclient.proxy.nonProxyHostsPattern=itmiwang",
                        "shenyu.httpclient.ssl.X509Certificate[]=[]",
                        "shenyu.httpclient.ssl.handshakeTimeout=10000",
                        "shenyu.httpclient.ssl.closeNotifyFlushTimeout=3000",
                        "shenyu.httpclient.ssl.closeNotifyReadTimeout=0"
                )
                .run(context -> {
                    HttpClientProperties properties = context.getBean("httpClientProperties", HttpClientProperties.class);
                    assertNotNull(properties);
                    assertThat(properties.getConnectTimeout(), is(3));
                    assertThat(properties.getResponseTimeout(), is(Duration.ZERO));
                    assertThat(properties.getPool().getType(), is(HttpClientProperties.Pool.PoolType.FIXED));
                    assertThat(properties.getPool().getName(), is("proxy"));
                    assertThat(properties.getPool().getMaxConnections(), is(1));
                    assertThat(properties.getPool().getAcquireTimeout(), is(ConnectionProvider.DEFAULT_POOL_ACQUIRE_TIMEOUT));
                    assertThat(properties.getPool().getPendingAcquireMaxCount(), is(7));
                    assertThat(properties.getPool().getMaxPendingAcquires(), is(7));
                    assertThat(properties.getProxy().getHost(), is("http://localhost"));
                    assertThat(properties.getProxy().getPort(), is(18848));
                    assertThat(properties.getProxy().getUsername(), is("itmiwang"));
                    assertThat(properties.getProxy().getPassword(), is("itmiwang"));
                    assertThat(properties.getProxy().getNonProxyHostsPattern(), is("itmiwang"));
                    assertThat(properties.getSsl().getHandshakeTimeout(), is(Duration.ofMillis(10000)));
                    assertNotNull(properties.getSsl().getTrustedX509Certificates());
                    assertThat(properties.getSsl().getCloseNotifyFlushTimeout(), is(Duration.ofMillis(3000)));
                    assertThat(properties.getSsl().getCloseNotifyReadTimeout(), is(Duration.ZERO));
                });
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(ints = 18848)
    void proxyPortFollowsClientConfiguration(final Integer port) {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getProxy().setHost("127.0.0.1");
        properties.getProxy().setPort(port);
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        HttpClient client = factory.createInstance();
        try {
            InetSocketAddress address = (InetSocketAddress) client.configuration().proxyProviderSupplier().get().getProxyAddress();
            assertThat(address.getPort(), is(Objects.requireNonNullElse(port, 0)));
        } finally {
            factory.destroyInstance(client);
        }
    }

    @Test
    @ExtendWith(OutputCaptureExtension.class)
    void elasticStartupWarnsWithEffectiveDefaultQueue(final CapturedOutput output) {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setType(HttpClientProperties.Pool.PoolType.ELASTIC);
        properties.getPool().setMaxConnections(3);
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        HttpClient client = factory.createInstance();
        try {
            org.junit.jupiter.api.Assertions.assertTrue(output.getOut().contains("ELASTIC no longer implies unbounded capacity"));
            org.junit.jupiter.api.Assertions.assertTrue(output.getOut().contains("maxConnections=3, pendingAcquireMaxCount=6, acquireTimeout=3000ms"));
        } finally {
            factory.destroyInstance(client);
        }
    }

    @Test
    void metricsEnabledWithoutMicrometerFailsWithConfigurationMessage() {
        ClassLoader original = Thread.currentThread().getContextClassLoader();
        Thread.currentThread().setContextClassLoader(new FilteredClassLoader("io.micrometer"));
        try {
            HttpClientProperties properties = new HttpClientProperties();
            HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
            HttpClient client = factory.createInstance();
            factory.destroyInstance(client);
            properties.getPool().setMetrics(true);
            IllegalStateException failure = assertThrows(IllegalStateException.class, factory::createInstance);
            assertThat(failure.getMessage(), is("pool.metrics requires micrometer-core on the classpath"));
        } finally {
            Thread.currentThread().setContextClassLoader(original);
        }
    }

    @Test
    public void testFixedConnectionPoolUsesBoundedPendingQueue() {
        HttpClientProperties.Pool pool = new HttpClientProperties.Pool();
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        HttpClientFactory factory = new HttpClientFactory(new HttpClientProperties(), null, new ServerProperties());

        factory.buildFixedConnectionPool(pool, builder);

        verify(builder).maxConnections(ConnectionProvider.DEFAULT_POOL_MAX_CONNECTIONS);
        verify(builder).pendingAcquireTimeout(Duration.ofMillis(3000L));
        verify(builder).pendingAcquireMaxCount(2 * ConnectionProvider.DEFAULT_POOL_MAX_CONNECTIONS);
    }

    @Test
    void explicitQueueLimitAndLegacyUnboundedOptIn() {
        HttpClientProperties properties = new HttpClientProperties();
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        properties.getPool().setPendingAcquireMaxCount(3);
        factory.buildFixedConnectionPool(properties.getPool(), builder);
        verify(builder).pendingAcquireMaxCount(3);
        properties.getPool().setPendingAcquireMaxCount(-1);
        factory.buildElasticConnectionPool(builder);
        verify(builder).pendingAcquireMaxCount(-1);
    }

    @ParameterizedTest
    @ValueSource(ints = {0, -2, Integer.MIN_VALUE})
    void invalidQueueCountsAreRejected(final int count) {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setPendingAcquireMaxCount(count);
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        assertThrows(IllegalArgumentException.class, () -> factory.buildFixedConnectionPool(properties.getPool(), ConnectionProvider.builder("test")));
        assertThrows(IllegalArgumentException.class, () -> factory.buildElasticConnectionPool(ConnectionProvider.builder("test")));
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(ints = {0, -1})
    void invalidConnectionLimitsFailBeforeBuildingEitherPoolType(final Integer count) {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setMaxConnections(count);
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        assertThrows(IllegalArgumentException.class, () -> factory.buildFixedConnectionPool(properties.getPool(), ConnectionProvider.builder("test")));
        assertThrows(IllegalArgumentException.class, () -> factory.buildElasticConnectionPool(ConnectionProvider.builder("test")));
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(longs = {-1})
    void invalidAcquisitionTimeoutsFailBeforeBuildingEitherPoolType(final Long timeout) {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setAcquireTimeout(timeout);
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        assertThrows(IllegalArgumentException.class, () -> factory.buildFixedConnectionPool(properties.getPool(), ConnectionProvider.builder("test")));
        assertThrows(IllegalArgumentException.class, () -> factory.buildElasticConnectionPool(ConnectionProvider.builder("test")));
    }

    @Test
    void derivedQueueLimitDoesNotOverflow() {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setMaxConnections(Integer.MAX_VALUE);
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        new HttpClientFactory(properties, null, new ServerProperties()).buildFixedConnectionPool(properties.getPool(), builder);
        verify(builder).pendingAcquireMaxCount(Integer.MAX_VALUE);
    }

    @Test
    void metricsAreOptInAndDisabledPoolStillBypassesLimits() {
        HttpClientProperties properties = new HttpClientProperties();
        properties.getPool().setName("metrics-disabled");
        HttpClientFactory factory = new HttpClientFactory(properties, null, new ServerProperties());
        HttpClient client = factory.createInstance();
        assertThat(Metrics.globalRegistry.find("shenyu.httpclient.pool.acquire").tag("name", "metrics-disabled").timers().isEmpty(), is(true));
        client.configuration().connectionProvider().dispose();
        properties.getPool().setType(HttpClientProperties.Pool.PoolType.DISABLED);
        properties.getPool().setMaxConnections(0);
        properties.getPool().setPendingAcquireMaxCount(0);
        assertNotNull(factory.createInstance());
    }

    @Test
    public void testFixedConnectionPoolExplicitMaxPendingAcquires() {
        HttpClientProperties.Pool pool = new HttpClientProperties.Pool();
        pool.setMaxPendingAcquires(100);
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        HttpClientFactory factory = new HttpClientFactory(new HttpClientProperties(), null, new ServerProperties());

        factory.buildFixedConnectionPool(pool, builder);

        verify(builder).maxConnections(ConnectionProvider.DEFAULT_POOL_MAX_CONNECTIONS);
        verify(builder).pendingAcquireTimeout(Duration.ofMillis(3000L));
        verify(builder).pendingAcquireMaxCount(100);
    }

    @Test
    public void testFixedConnectionPoolInvalidMaxPendingAcquires() {
        HttpClientProperties.Pool pool = new HttpClientProperties.Pool();
        pool.setMaxPendingAcquires(0);
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        HttpClientFactory factory = new HttpClientFactory(new HttpClientProperties(), null, new ServerProperties());

        assertThrows(IllegalArgumentException.class, () -> factory.buildFixedConnectionPool(pool, builder));
    }

    @Test
    public void testElasticConnectionPoolExplicitMaxPendingAcquires() {
        HttpClientProperties.Pool pool = new HttpClientProperties.Pool();
        pool.setMaxConnections(7);
        pool.setAcquireTimeout(321L);
        pool.setMaxPendingAcquires(50);
        Builder builder = mock(Builder.class, Answers.RETURNS_SELF);
        HttpClientFactory factory = new HttpClientFactory(new HttpClientProperties(), null, new ServerProperties());

        factory.buildElasticConnectionPool(pool, builder);

        verify(builder).maxConnections(7);
        verify(builder).pendingAcquireTimeout(Duration.ofMillis(321L));
        verify(builder).pendingAcquireMaxCount(50);
    }

    @Test
    public void testHttpClient() {
        applicationContextRunner
                .withPropertyValues("debug=true")
                .run(context -> {
                    HttpClient client = context.getBean("httpClient", HttpClient.class);
                    assertNotNull(client);
                });
    }

    @Test
    public void testWebClientPlugin() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy=webClient"
                )
                .run(context -> {
                    ShenyuPlugin plugin = context.getBean("webClientPlugin", ShenyuPlugin.class);
                    assertNotNull(plugin);
                });
    }

    @Test
    public void testNettyHttpClientPlugin() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy=netty"
                )
                .run(context -> {
                    ShenyuPlugin plugin = context.getBean("nettyHttpClientPlugin", ShenyuPlugin.class);
                    assertNotNull(plugin);
                });
    }

    @Test
    public void testDefaultStrategyRegistersNettyPlugin() {
        applicationContextRunner
                .withPropertyValues("debug=true")
                .run(context -> {
                    ShenyuPlugin plugin = context.getBean("nettyHttpClientPlugin", ShenyuPlugin.class);
                    assertNotNull(plugin);
                });
    }

    @Test
    public void testNettyStrategyIsMatchedCaseInsensitively() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy=NETTY"
                )
                .run(context -> {
                    ShenyuPlugin plugin = context.getBean("nettyHttpClientPlugin", ShenyuPlugin.class);
                    assertNotNull(plugin);
                });
    }

    @Test
    public void testWebClientStrategyIsMatchedCaseInsensitively() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy=webclient"
                )
                .run(context -> {
                    ShenyuPlugin plugin = context.getBean("webClientPlugin", ShenyuPlugin.class);
                    assertNotNull(plugin);
                });
    }

    @Test
    public void testInvalidStrategyFailsStartup() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy=web-client"
                )
                .run(context -> {
                    Throwable failure = context.getStartupFailure();
                    assertNotNull(failure, "the application context must fail to start for an unsupported strategy");
                    Throwable rootCause = NestedExceptionUtils.getMostSpecificCause(failure);
                    assertInstanceOf(IllegalStateException.class, rootCause);
                    assertTrue(rootCause.getMessage().contains("shenyu.httpclient.strategy"), rootCause.getMessage());
                    assertTrue(rootCause.getMessage().contains("netty"), rootCause.getMessage());
                    assertTrue(rootCause.getMessage().contains("webClient"), rootCause.getMessage());
                });
    }

    @Test
    public void testBlankStrategyFailsStartup() {
        applicationContextRunner
                .withPropertyValues(
                        "debug=true",
                        "shenyu.httpclient.strategy="
                )
                .run(context -> {
                    Throwable failure = context.getStartupFailure();
                    assertNotNull(failure, "the application context must fail to start for a blank strategy");
                    Throwable rootCause = NestedExceptionUtils.getMostSpecificCause(failure);
                    assertInstanceOf(IllegalStateException.class, rootCause);
                    assertTrue(rootCause.getMessage().contains("shenyu.httpclient.strategy"), rootCause.getMessage());
                });
    }

    @Test
    public void testNullValuedStrategyFailsStartup() {
        applicationContextRunner
                .withInitializer(context -> context.getEnvironment().getPropertySources()
                        .addFirst(new MapPropertySource("nullValuedStrategy",
                                Collections.singletonMap("shenyu.httpclient.strategy", null))))
                .run(context -> {
                    Throwable failure = context.getStartupFailure();
                    assertNotNull(failure, "the application context must fail to start for a null valued strategy");
                    Throwable rootCause = NestedExceptionUtils.getMostSpecificCause(failure);
                    assertInstanceOf(IllegalStateException.class, rootCause);
                    assertTrue(rootCause.getMessage().contains("shenyu.httpclient.strategy"), rootCause.getMessage());
                });
    }
}
