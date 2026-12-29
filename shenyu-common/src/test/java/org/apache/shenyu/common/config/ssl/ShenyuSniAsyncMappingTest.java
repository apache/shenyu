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

package org.apache.shenyu.common.config.ssl;

import io.netty.util.concurrent.Future;
import io.netty.util.concurrent.ImmediateEventExecutor;
import io.netty.util.concurrent.Promise;
import org.junit.jupiter.api.Test;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import reactor.netty.tcp.SslProvider;
import reactor.netty.tcp.TcpSslContextSpec;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test case for {@link ShenyuSniAsyncMapping}.
 */
class ShenyuSniAsyncMappingTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    @Test
    void shouldReplaceAndRemoveProviders() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        SslProvider first = provider();
        SslProvider second = provider();

        mapping.addSslProvider("localhost", first);
        assertSame(first, resolve(mapping, "localhost").getNow());

        mapping.addSslProvider("localhost", second);
        assertNotSame(first, resolve(mapping, "localhost").getNow());

        mapping.removeSslCertificate("localhost");
        assertFalse(resolve(mapping, "localhost").isSuccess());
    }

    @Test
    void shouldPreferExactDomainOverWildcardWhenBothMatch() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        SslProvider exact = provider();
        SslProvider wildcard = provider();
        mapping.addSslProvider("api.example.com", exact);
        mapping.addSslProvider("*.example.com", wildcard);

        assertSame(exact, resolve(mapping, "api.example.com").getNow());
    }

    @Test
    void shouldMatchWildcardDomains() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        mapping.addSslProvider("*.example.com", provider());

        assertNotNull(resolve(mapping, "api.example.com").getNow());
        assertFalse(resolve(mapping, "example.org").isSuccess());
    }

    @Test
    void shouldNotMatchMultipleLabelsWithSingleLabelWildcard() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        mapping.addSslProvider("*.example.com", provider());

        assertFalse(resolve(mapping, "a.b.example.com").isSuccess());
    }

    @Test
    void shouldMatchWildcardHostsCaseInsensitively() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        mapping.addSslProvider("*.example.com", provider());

        assertNotNull(resolve(mapping, "API.Example.COM").getNow());
    }

    private static SslProvider provider() throws IOException {
        TcpSslContextSpec spec = TcpSslContextSpec.forServer(new ByteArrayInputStream(readResource(CERTIFICATE_CHAIN)),
                new ByteArrayInputStream(readResource(PRIVATE_KEY)));
        return SslProvider.builder().sslContext(spec).build();
    }

    private static Future<SslProvider> resolve(final ShenyuSniAsyncMapping mapping, final String domain) {
        Promise<SslProvider> promise = ImmediateEventExecutor.INSTANCE.newPromise();
        return mapping.map(domain, promise);
    }

    private static byte[] readResource(final String path) throws IOException {
        try (InputStream input = ShenyuSniAsyncMappingTest.class.getResourceAsStream(path)) {
            assertNotNull(input, "Missing test resource " + path);
            return input.readAllBytes();
        }
    }
}
