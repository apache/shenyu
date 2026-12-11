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

package org.apache.shenyu.web.diagnostics;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.Test;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * Unit tests for {@link PluginInventoryCollector}.
 */
public final class PluginInventoryCollectorTest {

    @Test
    public void testCollectSkipsWhenBudgetAlreadyStopped() {
        ShenyuWebHandler webHandler = mock(ShenyuWebHandler.class);
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);
        assertEquals("plugins", collector.name());

        DiagnosticBudget budget = new DiagnosticBudget(1000L, 4096);
        budget.cancel();

        DiagnosticSection section = collector.collect(budget);
        assertEquals(SectionStatus.SKIPPED, section.getStatus());
        assertEquals("budget exhausted before start", section.getReason());
        assertEquals(0, section.getSizeBytes());
        verify(webHandler, never()).getPlugins();
    }

    @Test
    public void testCollectBuildsOrderedInventoryWithClassNameFallback() {
        ShenyuPlugin namedPlugin = new NamedTestPlugin("divide", 50);
        ShenyuPlugin unnamedPlugin = new UnnamedTestPlugin(100);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(namedPlugin, unnamedPlugin), null, new ShenyuConfig());
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);

        DiagnosticSection section = collector.collect(new DiagnosticBudget(1000L, 8192));

        assertEquals(SectionStatus.OK, section.getStatus());
        JsonObject root = JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertEquals(2, root.get("count").getAsInt());
        assertEquals(2, root.get("collected").getAsInt());

        JsonArray plugins = root.getAsJsonArray("plugins");
        assertEquals(2, plugins.size());
        JsonObject first = plugins.get(0).getAsJsonObject();
        assertEquals("divide", first.get("name").getAsString());
        assertEquals(NamedTestPlugin.class.getName(), first.get("class").getAsString());
        assertEquals(50, first.get("order").getAsInt());

        JsonObject second = plugins.get(1).getAsJsonObject();
        assertEquals("UnnamedTestPlugin", second.get("name").getAsString());
        assertEquals(UnnamedTestPlugin.class.getName(), second.get("class").getAsString());
        assertEquals(100, second.get("order").getAsInt());
    }

    @Test
    public void testCollectTruncatesWhenBudgetStopsMidInventory() {
        final DiagnosticBudget budget = new DiagnosticBudget(1000L, 8192);
        final ShenyuPlugin cancellingPlugin = new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return Mono.empty();
            }

            @Override
            public int getOrder() {
                budget.cancel();
                return 10;
            }

            @Override
            public String named() {
                return "first";
            }
        };
        ShenyuPlugin secondPlugin = new NamedTestPlugin("second", 20);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(cancellingPlugin, secondPlugin), null, new ShenyuConfig());
        PluginInventoryCollector collector = new PluginInventoryCollector(webHandler);

        DiagnosticSection section = collector.collect(budget);

        assertEquals(SectionStatus.TRUNCATED, section.getStatus());
        assertEquals("budget exhausted during inventory", section.getReason());
        JsonObject root = JsonParser.parseString(new String(section.getContent(), StandardCharsets.UTF_8)).getAsJsonObject();
        assertEquals(2, root.get("count").getAsInt());
        assertEquals(1, root.get("collected").getAsInt());
        assertEquals("first", root.getAsJsonArray("plugins").get(0).getAsJsonObject().get("name").getAsString());
    }

    private static final class NamedTestPlugin implements ShenyuPlugin {

        private final String name;

        private final int order;

        private NamedTestPlugin(final String name, final int order) {
            this.name = name;
            this.order = order;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public String named() {
            return name;
        }
    }

    private static final class UnnamedTestPlugin implements ShenyuPlugin {

        private final int order;

        private UnnamedTestPlugin(final int order) {
            this.order = order;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public String named() {
            return "";
        }
    }
}
