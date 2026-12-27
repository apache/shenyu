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

package org.apache.shenyu.plugin.metrics.prometheus;

import io.prometheus.client.CollectorRegistry;
import io.prometheus.client.Gauge;
import io.prometheus.client.exporter.HTTPServer;
import org.apache.shenyu.common.config.ShenyuConfig.MetricsConfig;
import org.apache.shenyu.common.metrics.LoggingQueueMetrics;
import org.apache.shenyu.common.metrics.AgentMcpCatalogMetrics;
import org.apache.shenyu.common.metrics.LoggingQueueMetrics.Mode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.ReflectUtils;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;
import org.hamcrest.MatcherAssert;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Field;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.hamcrest.CoreMatchers.is;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for PrometheusMetricsTrackerManager.
 */
public final class PrometheusMetricsServiceTest {

    private static final PrometheusMetricsService SERVICE = new PrometheusMetricsService();

    @BeforeEach
    public void init() {
        CollectorRegistry.defaultRegistry.clear();
    }
    
    @Test
    public void testRegistersOwnedCollectorsAcrossExporterRestarts() {
        long previousRecoveries = AgentMcpCatalogMetrics.totals().recoveries();
        LoggingQueueMetrics metrics = new LoggingQueueMetrics(getClass(), Mode.SINGLE, () -> 2, () -> 10);
        AgentMcpCatalogMetrics catalog = new AgentMcpCatalogMetrics(() -> new AgentMcpCatalogMetrics.Snapshot(2, 1, 1, 0, 5000, true, true, false));
        PrometheusMetricsService service = new PrometheusMetricsService();
        Gauge sharedGauge = Gauge.build().name("test_shared_exporter_gauge").help("Shared registry retention").register();
        sharedGauge.set(7);
        try {
            metrics.register();
            catalog.register();
            MetricsConfig config = new MetricsConfig();
            config.setProps(new Properties());
            config.setHost("127.0.0.1");
            config.setPort(0);
            PrometheusMetricsRegister register = new PrometheusMetricsRegister();
            service.start(config, register);
            service.start(config, register);
            assertEquals(2.0, CollectorRegistry.defaultRegistry.getSampleValue(LabelNames.LOGGING_QUEUE_SIZE,
                    new String[]{"collector", "mode"}, new String[]{getClass().getName(), "single"}));
            assertEquals(5.0, CollectorRegistry.defaultRegistry.getSampleValue(LabelNames.AGENT_MCP_CATALOG_LAST_SUCCESS_AGE_SECONDS));
            assertEquals(previousRecoveries + 1.0, CollectorRegistry.defaultRegistry.getSampleValue(LabelNames.AGENT_MCP_CATALOG_RECOVERIES_TOTAL));
            service.stop();
            assertNull(CollectorRegistry.defaultRegistry.getSampleValue(LabelNames.AGENT_MCP_CATALOG_LAST_SUCCESS_AGE_SECONDS));
            assertEquals(7.0, CollectorRegistry.defaultRegistry.getSampleValue("test_shared_exporter_gauge"));

            service.start(config, register);
            assertEquals(5.0, CollectorRegistry.defaultRegistry.getSampleValue(LabelNames.AGENT_MCP_CATALOG_LAST_SUCCESS_AGE_SECONDS));
            assertEquals(7.0, CollectorRegistry.defaultRegistry.getSampleValue("test_shared_exporter_gauge"));
        } finally {
            service.stop();
            metrics.unregister();
            catalog.unregister();
            CollectorRegistry.defaultRegistry.clear();
        }
    }

    @Test
    public void testRegistered() throws NoSuchFieldException, IllegalAccessException {
        AtomicBoolean registered = (AtomicBoolean) ReflectUtils.getFieldValue(SERVICE, "registered");
        assertNotNull(registered);
        registered.set(true);
        String jmxConfig = GsonUtils.getInstance().toJson("whitelistObjectNames:org.apache.cassandra.metrics:type=ColumnFamily");
        MetricsConfig metricsConfig = new MetricsConfig();
        metricsConfig.setName("test");
        metricsConfig.setPort(10119);
        metricsConfig.setJmxConfig(jmxConfig);
        SERVICE.start(metricsConfig, new PrometheusMetricsRegister());
        Field field = PrometheusMetricsService.class.getDeclaredField("server");
        field.setAccessible(true);
        HTTPServer httpServer = (HTTPServer) field.get(SERVICE);
        assertNotNull(httpServer);
        MatcherAssert.assertThat(httpServer.getPort(), is(10119));
        assertTrue(SERVICE.getRegistered().get());
    }
    
    @AfterAll
    public static void close() {
        SERVICE.stop();
    }
}
