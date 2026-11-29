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

import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import org.junit.jupiter.api.Test;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.Connection;
import reactor.netty.internal.shaded.reactor.pool.PoolAcquirePendingLimitException;
import reactor.netty.internal.shaded.reactor.pool.PoolAcquireTimeoutException;
import reactor.netty.resources.ConnectionProvider;

import java.time.Duration;
import java.util.Objects;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests {@link HttpClientConnectionProvider} autoscaling metric tracking without Micrometer.
 */
public final class HttpClientConnectionProviderMetricsTest {

    @Test
    public void testTracksPendingAcquiresOutcomesAndDisposeCleanup() {
        String poolName = "autoscaling-pool-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(16);

        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, 32);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(poolName);
            assertNotNull(exported);
            assertEquals(16, exported.getMaxConnections());
            assertEquals(32, exported.getMaxPendingAcquires());

            // Success path
            Connection conn = mock(Connection.class);
            doReturn(Mono.just(conn)).when(delegate).acquire(any(), any(), any(), any());
            provider.acquire(null, null, null, null).block(Duration.ofSeconds(5));
            assertEquals(0L, exported.getPendingAcquires());
            assertEquals(1L, exported.getOutcomeCount(Outcome.SUCCESS));

            // Pending limit rejection
            doReturn(Mono.error(new RuntimeException(new PoolAcquirePendingLimitException(32))))
                    .when(delegate).acquire(any(), any(), any(), any());
            provider.acquire(null, null, null, null).onErrorComplete().block(Duration.ofSeconds(5));
            assertEquals(0L, exported.getPendingAcquires());
            assertEquals(1L, exported.getOutcomeCount(Outcome.REJECTED));

            // Acquire timeout
            doReturn(Mono.error(new PoolAcquireTimeoutException(Duration.ofMillis(100))))
                    .when(delegate).acquire(any(), any(), any(), any());
            provider.acquire(null, null, null, null).onErrorComplete().block(Duration.ofSeconds(5));
            assertEquals(0L, exported.getPendingAcquires());
            assertEquals(1L, exported.getOutcomeCount(Outcome.TIMEOUT));

            // Pending gauge and cancellation
            Sinks.One<Connection> pending = Sinks.one();
            doReturn(pending.asMono()).when(delegate).acquire(any(), any(), any(), any());
            Disposable sub = provider.acquire(null, null, null, null).subscribe();
            assertEquals(1L, exported.getPendingAcquires());
            sub.dispose();
            assertEquals(0L, exported.getPendingAcquires());
            assertEquals(1L, exported.getOutcomeCount(Outcome.CANCELLED));
        } finally {
            provider.dispose();
        }
        assertFalse(HttpClientPoolAutoscalingMetrics.registered().stream()
                .anyMatch(pool -> poolName.equals(pool.getPoolName())));
    }

    @Test
    public void testDisposeUnregistersOnlyOnSuccessfulDisposalAndAllowsUnnamedDelegates() {
        ConnectionProvider unnamed = mock(ConnectionProvider.class);
        Connection conn = mock(Connection.class);
        doReturn(Mono.just(conn)).when(unnamed).acquire(any(), any(), any(), any());
        HttpClientConnectionProvider unnamedProvider = new HttpClientConnectionProvider(unnamed, false, 8);
        assertEquals(conn, unnamedProvider.acquire(null, null, null, null).block(Duration.ofSeconds(5)));
        unnamedProvider.dispose();

        String poolName = "autoscaling-dispose-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(8);
        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, 16);
        try {
            // Cancelled disposeLater keeps registration
            Sinks.Empty<Void> pendingDispose = Sinks.empty();
            when(delegate.disposeLater()).thenReturn(pendingDispose.asMono());
            Disposable disposeSub = provider.disposeLater().subscribe();
            disposeSub.dispose();
            assertNotNull(findPool(poolName));

            // Failing synchronous dispose keeps registration
            doThrow(new IllegalStateException("dispose failed")).when(delegate).dispose();
            assertThrows(IllegalStateException.class, provider::dispose);
            assertNotNull(findPool(poolName));

            // Completed disposeLater unregisters cleanly
            when(delegate.disposeLater()).thenReturn(Mono.empty());
            provider.disposeLater().block(Duration.ofSeconds(5));
            assertNull(findPool(poolName));
        } finally {
            HttpClientPoolAutoscalingMetrics remaining = findPool(poolName);
            if (Objects.nonNull(remaining)) {
                remaining.unregister();
            }
        }
    }

    private HttpClientPoolAutoscalingMetrics findPool(final String poolName) {
        return HttpClientPoolAutoscalingMetrics.registered().stream()
                .filter(pool -> poolName.equals(pool.getPoolName()))
                .findFirst()
                .orElse(null);
    }
}
