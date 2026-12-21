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
import feign.Response;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.beans.BeanUtils;
import org.springframework.beans.factory.BeanFactory;
import org.springframework.cloud.client.DefaultServiceInstance;
import org.springframework.cloud.openfeign.loadbalancer.FeignBlockingLoadBalancerClient;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class ShenyuClientCapabilityTest {

    private final ShenyuClientCapability capability = BeanUtils.instantiateClass(ShenyuClientCapability.class);

    private final BeanFactory factory = mock(BeanFactory.class);

    private final ShenyuDiscoveryClient discovery = mock(ShenyuDiscoveryClient.class);

    private final Client delegate = mock(Client.class);

    private final Request.Options options = new Request.Options();

    @Test
    void testRewritePreservesRequestAndResponse() throws IOException {
        verifyRewrite(delegate);
    }

    @Test
    void testBypassLoadBalancer() throws IOException {
        FeignBlockingLoadBalancerClient client = mock(FeignBlockingLoadBalancerClient.class);
        when(client.getDelegate()).thenReturn(delegate);
        verifyRewrite(client);
    }

    @Test
    void testDelegateFailurePropagates() throws IOException {
        capability.setBeanFactory(factory);
        when(factory.getBean(ShenyuDiscoveryClient.class)).thenReturn(discovery);
        when(discovery.getInstance("orders")).thenReturn(new DefaultServiceInstance("node", "orders", "gateway.test", 8080, false));
        IOException failure = new IOException("connection closed");
        when(delegate.execute(any(), same(options))).thenThrow(failure);
        Client client = capability.enrich(delegate);
        assertSame(failure, assertThrows(IOException.class, () -> client.execute(request("http://orders/items"), options)));
        verify(delegate).execute(any(), same(options));
    }

    @Test
    void testRejectMissingHostBeforeDiscovery() {
        capability.setBeanFactory(factory);
        Client client = capability.enrich(delegate);
        assertThrows(IllegalStateException.class, () -> client.execute(request("/orders"), options));
        verifyNoInteractions(factory, delegate);
    }

    @Test
    void testDiscoveryFailureStopsExecution() {
        capability.setBeanFactory(factory);
        when(factory.getBean(ShenyuDiscoveryClient.class)).thenReturn(discovery);
        IllegalStateException failure = new IllegalStateException("unavailable");
        when(discovery.getInstance("orders")).thenThrow(failure);
        Client client = capability.enrich(delegate);
        assertSame(failure, assertThrows(IllegalStateException.class, () -> client.execute(request("http://orders/items"), options)));
        verifyNoInteractions(delegate);
    }

    private void verifyRewrite(final Client client) throws IOException {
        capability.setBeanFactory(factory);
        when(factory.getBean(ShenyuDiscoveryClient.class)).thenReturn(discovery);
        when(discovery.getInstance("orders")).thenReturn(new DefaultServiceInstance("node", "orders", "gateway.test", 8443, true));
        Request original = request("http://orders:8080/items/a%2Fb?q=a%20b");
        Response response = Response.builder().request(original).status(201).build();
        when(delegate.execute(any(), same(options))).thenReturn(response);

        assertSame(response, capability.enrich(client).execute(original, options));
        ArgumentCaptor<Request> captor = ArgumentCaptor.forClass(Request.class);
        verify(delegate).execute(captor.capture(), same(options));
        Request rewritten = captor.getValue();
        assertEquals("https://gateway.test:8443/items/a%2Fb?q=a%20b", rewritten.url());
        assertEquals(original.httpMethod(), rewritten.httpMethod());
        assertEquals(original.headers(), rewritten.headers());
        assertArrayEquals(original.body(), rewritten.body());
        assertEquals(original.charset(), rewritten.charset());
        assertSame(original.requestTemplate(), rewritten.requestTemplate());
    }

    private Request request(final String url) {
        return Request.create(Request.HttpMethod.POST, url, Map.of("X-Test", List.of("one", "two")),
                "payload".getBytes(StandardCharsets.UTF_8), StandardCharsets.UTF_8, new RequestTemplate());
    }
}
