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

package org.apache.shenyu.sdk.feign;

import feign.Client;
import feign.Request;
import feign.RequestTemplate;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.springframework.beans.BeanUtils;
import org.springframework.beans.factory.BeanFactory;
import org.springframework.cloud.client.ServiceInstance;

import java.io.IOException;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ShenyuDiscoveryClient}.
 */
class ShenyuDiscoveryClientTest {

    @ParameterizedTest
    @ValueSource(strings = {" 127.0.0.1:9195 ", " http://127.0.0.1:9195 ", " , 127.0.0.1:9195 , "})
    void testGetInstanceWithWhitespaceInLocalServerList(final String servers) {
        ShenyuDiscoveryClient client = new ShenyuDiscoveryClient(new RegisterConfig("local", servers, new Properties()));

        ServiceInstance instance = client.getInstance("gateway");

        assertEquals("127.0.0.1", instance.getHost());
        assertEquals(9195, instance.getPort());
    }

    @ParameterizedTest
    @CsvSource({
        "https://gw.example:8443, , https://gw.example:8443/items",
        "HTTPS://gw.example:8443, , https://gw.example:8443/items",
        "https://gw.example, , https://gw.example:443/items",
        "http://gw.example:9195, https, http://gw.example:9195/items",
        "gw.example:8443, https, https://gw.example:8443/items",
        "gw.example:9195, , http://gw.example:9195/items"
    })
    void testRequestUsesTheSchemeOfTheGatewayAddress(final String serverLists, final String scheme, final String expected) throws IOException {
        RegisterConfig config = config(scheme);
        config.setServerLists(serverLists);

        assertEquals(expected, sentUrl(new ShenyuDiscoveryClient(config)));
    }

    @Test
    void testRegisteredGatewayUsesTheConfiguredScheme() throws IOException {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        when(repository.selectInstances("orders")).thenReturn(List.of(InstanceEntity.builder().host("10.0.0.1").port(8443).build()));

        assertEquals("https://10.0.0.1:8443/items", sentUrl(new ShenyuDiscoveryClient(repository, config("https"))));
        assertEquals("http://10.0.0.1:8443/items", sentUrl(new ShenyuDiscoveryClient(repository, config(null))));
    }

    private RegisterConfig config(final String scheme) {
        Properties properties = new Properties();
        if (Objects.nonNull(scheme)) {
            properties.setProperty("scheme", scheme);
        }
        RegisterConfig config = new RegisterConfig();
        config.setProps(properties);
        return config;
    }

    private String sentUrl(final ShenyuDiscoveryClient discoveryClient) throws IOException {
        BeanFactory factory = mock(BeanFactory.class);
        when(factory.getBean(ShenyuDiscoveryClient.class)).thenReturn(discoveryClient);
        ShenyuClientCapability capability = BeanUtils.instantiateClass(ShenyuClientCapability.class);
        capability.setBeanFactory(factory);
        Client delegate = mock(Client.class);
        capability.enrich(delegate).execute(Request.create(Request.HttpMethod.GET, "http://orders/items", Map.of(), null, null, new RequestTemplate()), new Request.Options());
        ArgumentCaptor<Request> sent = ArgumentCaptor.forClass(Request.class);
        verify(delegate).execute(sent.capture(), any());
        return sent.getValue().url();
    }
}
