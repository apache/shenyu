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

package org.apache.shenyu.client.core.register;

import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.path.InstancePathConstants;
import org.apache.shenyu.register.common.config.ShenyuDiscoveryConfig;
import org.apache.shenyu.spi.ExtensionLoader;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.context.ApplicationContext;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.core.Ordered;

import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link InstanceRegisterListener}.
 */
public final class InstanceRegisterListenerTest {

    private static final String REGISTER_PATH = "/shenyu/register/instance";

    private static final String SERVER_LIST = "localhost:8848";

    private static final String APP_NAME = "testApp";

    private static final String PROTOCOL = "http://";

    private static final String URL = "127.0.0.1:8080";

    private ApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        StubInstanceRegisterRepository.reset();
        applicationContext = mock(ApplicationContext.class);
    }

    @AfterEach
    public void tearDown() {
        StubInstanceRegisterRepository.reset();
    }

    @Test
    public void testGetOrderIsHighestPrecedence() {
        assertEquals(Ordered.HIGHEST_PRECEDENCE, newListener("test", upstream()).getOrder());
    }

    @Test
    public void testConstructorAppliesWarmupProps() {
        DiscoveryUpstreamData upstream = upstream();

        newListener("test", upstream);

        assertEquals("{\"warmupTime\":\"10\"}", upstream.getProps());
    }

    @Test
    public void testBlankRegisterTypeSkipsRegistration() {
        InstanceRegisterListener listener = newListener("  ", upstream());

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertTrue(StubInstanceRegisterRepository.instances().isEmpty());
        assertTrue(StubInstanceRegisterRepository.configs().isEmpty());
    }

    @Test
    public void testLocalRegisterTypeSkipsRegistration() {
        InstanceRegisterListener listener = newListener("LOCAL", upstream());

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertTrue(StubInstanceRegisterRepository.instances().isEmpty());
        assertTrue(StubInstanceRegisterRepository.configs().isEmpty());
    }

    @Test
    public void testInstanceIsRegisteredForNonZookeeperType() {
        ShenyuDiscoveryConfig discoveryConfig = discoveryConfig("test");
        InstanceRegisterListener listener = new InstanceRegisterListener(upstream(), discoveryConfig);

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertEquals(1, StubInstanceRegisterRepository.instances().size());
        InstanceEntity instance = StubInstanceRegisterRepository.instances().get(0);
        assertEquals("127.0.0.1", instance.getHost());
        assertEquals(Integer.valueOf(8080), instance.getPort());
        assertEquals(APP_NAME, instance.getAppName());
        assertEquals(1, instance.getStatus());
        assertEquals(50, instance.getWeight());
        assertEquals(1, StubInstanceRegisterRepository.configs().size());
        RegisterConfig registerConfig = StubInstanceRegisterRepository.configs().get(0);
        assertEquals("test", registerConfig.getRegisterType());
        assertEquals(SERVER_LIST, registerConfig.getServerLists());
        assertEquals(REGISTER_PATH, registerConfig.getProps().getProperty("watchPath"));
        assertEquals(REGISTER_PATH, discoveryConfig.getRegisterPath());
    }

    @Test
    public void testZookeeperTypeSkipsWatchPathAndRewritesRegisterPath() {
        ShenyuDiscoveryConfig discoveryConfig = discoveryConfig("zookeeper");
        InstanceRegisterListener listener = new InstanceRegisterListener(upstream(), discoveryConfig);

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertEquals(1, StubInstanceRegisterRepository.instances().size());
        RegisterConfig registerConfig = StubInstanceRegisterRepository.configs().get(0);
        assertFalse(registerConfig.getProps().containsKey("watchPath"));
        assertEquals(InstancePathConstants.buildInstanceParentPath(APP_NAME), discoveryConfig.getRegisterPath());
    }

    @Test
    public void testNullDiscoveryPropsFallBackToEmptyProperties() {
        ShenyuDiscoveryConfig discoveryConfig = discoveryConfig("test");
        discoveryConfig.setProps(null);
        InstanceRegisterListener listener = new InstanceRegisterListener(upstream(), discoveryConfig);

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        assertEquals(1, StubInstanceRegisterRepository.instances().size());
        assertNull(StubInstanceRegisterRepository.instances().get(0).getAppName());
        assertEquals(REGISTER_PATH, StubInstanceRegisterRepository.configs().get(0).getProps().getProperty("watchPath"));
    }

    @Test
    public void testUnknownRegisterTypeThrowsShenyuException() {
        InstanceRegisterListener listener = newListener("unknownRegisterType", upstream());

        assertThrows(ShenyuException.class, () -> listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext)));
        assertTrue(StubInstanceRegisterRepository.instances().isEmpty());
    }

    @Test
    public void testFailedRegistrationCanRetryAndSuccessIsNotRepeated() {
        InstanceRegisterListener listener = newListener("test", upstream());
        ContextRefreshedEvent event = new ContextRefreshedEvent(applicationContext);
        ShenyuInstanceRegisterRepository failed = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository healthy = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> loader = mock();
        when(loader.getJoin("test")).thenReturn(failed, healthy);
        doThrow(new ShenyuException("unavailable")).when(failed).persistInstance(any());

        try (MockedStatic<ExtensionLoader> extensions = mockStatic(ExtensionLoader.class)) {
            extensions.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(loader);
            assertThrows(ShenyuException.class, () -> listener.onApplicationEvent(event));
            verify(failed).close();

            listener.onApplicationEvent(event);
            listener.onApplicationEvent(event);
            verify(healthy).init(any());
            verify(healthy).persistInstance(any());
            verify(healthy, never()).close();
        }
    }

    @Test
    public void testInvalidUpstreamUrlThrowsShenyuException() {
        DiscoveryUpstreamData upstream = upstream();
        upstream.setUrl("not a valid uri");
        InstanceRegisterListener listener = newListener("test", upstream);

        assertThrows(ShenyuException.class, () -> listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext)));
        assertTrue(StubInstanceRegisterRepository.instances().isEmpty());
    }

    private InstanceRegisterListener newListener(final String type, final DiscoveryUpstreamData upstream) {
        return new InstanceRegisterListener(upstream, discoveryConfig(type));
    }

    private static ShenyuDiscoveryConfig discoveryConfig(final String type) {
        ShenyuDiscoveryConfig discoveryConfig = new ShenyuDiscoveryConfig();
        discoveryConfig.setType(type);
        discoveryConfig.setServerList(SERVER_LIST);
        discoveryConfig.setRegisterPath(REGISTER_PATH);
        Properties props = new Properties();
        props.setProperty("name", APP_NAME);
        discoveryConfig.setProps(props);
        return discoveryConfig;
    }

    private static DiscoveryUpstreamData upstream() {
        DiscoveryUpstreamData upstream = new DiscoveryUpstreamData();
        upstream.setProtocol(PROTOCOL);
        upstream.setUrl(URL);
        upstream.setStatus(1);
        upstream.setWeight(50);
        return upstream;
    }
}
