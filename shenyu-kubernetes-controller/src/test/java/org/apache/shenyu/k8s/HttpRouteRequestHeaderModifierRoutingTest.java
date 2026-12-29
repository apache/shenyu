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

package org.apache.shenyu.k8s;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSlice;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.HttpRouteParser;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.condition.strategy.MatchStrategyFactory;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.DeferredRequestHeader;
import org.apache.shenyu.plugin.request.RequestPlugin;
import org.apache.shenyu.plugin.request.handler.RequestPluginHandler;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpHeaders;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.List;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Regression coverage for a rule that matches on a header and rewrites the same header with
 * RequestHeaderModifier: route selection must still evaluate the unmodified request headers.
 */
public final class HttpRouteRequestHeaderModifierRoutingTest {

    private static final String NAMESPACE = "test-ns";

    private static final String SERVICE_NAME = "test-service";

    private static final int SERVICE_PORT = 8080;

    @Test
    public void testHeaderMatchAndSameHeaderModifierKeepOriginalHeaderForRouteSelection() {
        DynamicKubernetesObject route = buildRouteWithHeaderMatchAndModifier();
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(route, List.of());
        Assertions.assertNull(config.getRuleRejectionMessage());

        IngressConfiguration divideConfig = config.getRouteConfigList().stream()
                .filter(rc -> PluginEnum.DIVIDE.getName().equals(rc.getSelectorData().getPluginName()))
                .findFirst().orElseThrow();
        IngressConfiguration requestConfig = config.getRouteConfigList().stream()
                .filter(rc -> PluginEnum.REQUEST.getName().equals(rc.getSelectorData().getPluginName()))
                .findFirst().orElseThrow();
        RuleData divideRule = divideConfig.getRuleDataList().get(0);
        RuleData requestRule = requestConfig.getRuleDataList().get(0);
        RequestHandle handle = GsonUtils.getInstance().fromJson(requestRule.getHandle(), RequestHandle.class);
        Assertions.assertEquals(Boolean.TRUE, handle.getDeferHeaderModification());
        Assertions.assertEquals("rewritten", handle.getHeader().getSetHeaders().get("X-Mode"));
        // Both plugins keep matching the original header value; only the upstream request is rewritten.
        Assertions.assertEquals("original", headerConditionValue(divideConfig.getSelectorData().getConditionList(), "X-Mode"));
        Assertions.assertEquals("original", headerConditionValue(requestConfig.getSelectorData().getConditionList(), "X-Mode"));

        BaseDataCache cache = BaseDataCache.getInstance();
        PluginData pluginData = PluginData.builder().name(PluginEnum.REQUEST.getName()).enabled(true).build();
        cache.cachePluginData(pluginData);
        cache.cacheSelectData(requestConfig.getSelectorData());
        cache.cacheRuleData(requestRule);
        new RequestPluginHandler().handlerRule(requestRule);
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        try {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/header-match")
                    .header("X-Mode", "original").header("X-Remove", "value").build());
            List<ServerWebExchange> passed = new ArrayList<>();
            new RequestPlugin().execute(exchange, routed -> {
                passed.add(routed);
                return Mono.empty();
            }).block();

            Assertions.assertEquals(1, passed.size());
            ServerWebExchange routed = passed.get(0);
            // Route selection sees the unmodified request, so the divide selector and rule still match.
            Assertions.assertEquals("original", routed.getRequest().getHeaders().getFirst("X-Mode"));
            Assertions.assertEquals("value", routed.getRequest().getHeaders().getFirst("X-Remove"));
            Assertions.assertTrue(MatchStrategyFactory.match(divideConfig.getSelectorData().getMatchMode(),
                    divideConfig.getSelectorData().getConditionList(), routed));
            Assertions.assertTrue(MatchStrategyFactory.match(divideRule.getMatchMode(),
                    divideRule.getConditionDataList(), routed));

            // The upstream HTTP client applies the deferred modification to its outgoing headers.
            HttpHeaders upstream = new HttpHeaders();
            upstream.addAll(routed.getRequest().getHeaders());
            DeferredRequestHeader.applyDeferred(routed, upstream);
            Assertions.assertEquals("rewritten", upstream.getFirst("X-Mode"));
            Assertions.assertEquals("added", upstream.getFirst("X-Added"));
            Assertions.assertFalse(upstream.containsHeader("X-Remove"));
            Assertions.assertEquals("original", routed.getRequest().getHeaders().getFirst("X-Mode"));

            // A request whose header does not match the original condition still misses the route selector.
            MockServerWebExchange other = MockServerWebExchange.from(MockServerHttpRequest.get("/header-match")
                    .header("X-Mode", "rewritten").build());
            Assertions.assertFalse(MatchStrategyFactory.match(divideConfig.getSelectorData().getMatchMode(),
                    divideConfig.getSelectorData().getConditionList(), other));
        } finally {
            cache.removeSelectData(requestConfig.getSelectorData());
            cache.removeRuleData(requestRule);
            cache.removePluginData(pluginData);
            RequestPluginHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(requestRule));
        }
    }

    private String headerConditionValue(final List<ConditionData> conditions, final String headerName) {
        return conditions.stream()
                .filter(condition -> ParamTypeEnum.HEADER.getName().equals(condition.getParamType()))
                .filter(condition -> headerName.equals(condition.getParamName()))
                .filter(condition -> OperatorEnum.EQ.getAlias().equals(condition.getOperator()))
                .map(ConditionData::getParamValue)
                .findFirst().orElse(null);
    }

    private DynamicKubernetesObject buildRouteWithHeaderMatchAndModifier() {
        JsonObject metadata = new JsonObject();
        metadata.addProperty("namespace", NAMESPACE);
        metadata.addProperty("name", "header-route");

        JsonObject parentRef = new JsonObject();
        parentRef.addProperty("name", "shenyu-gateway");
        parentRef.addProperty("namespace", NAMESPACE);
        JsonArray parentRefs = new JsonArray();
        parentRefs.add(parentRef);

        JsonObject backendRef = new JsonObject();
        backendRef.addProperty("name", SERVICE_NAME);
        backendRef.addProperty("port", SERVICE_PORT);
        JsonArray backendRefs = new JsonArray();
        backendRefs.add(backendRef);

        JsonObject pathMatch = new JsonObject();
        pathMatch.addProperty("type", "PathPrefix");
        pathMatch.addProperty("value", "/header-match");
        JsonObject header = new JsonObject();
        header.addProperty("name", "X-Mode");
        header.addProperty("value", "original");
        header.addProperty("type", "Exact");
        JsonArray headers = new JsonArray();
        headers.add(header);
        JsonObject match = new JsonObject();
        match.add("path", pathMatch);
        match.add("headers", headers);
        JsonArray matches = new JsonArray();
        matches.add(match);

        JsonObject rule = new JsonObject();
        rule.add("backendRefs", backendRefs);
        rule.add("matches", matches);
        rule.add("filters", JsonParser.parseString("[{\"type\":\"RequestHeaderModifier\",\"requestHeaderModifier\":{"
                + "\"set\":[{\"name\":\"X-Mode\",\"value\":\"rewritten\"}],"
                + "\"add\":[{\"name\":\"X-Added\",\"value\":\"added\"}],"
                + "\"remove\":[\"X-Remove\"]}}]"));
        JsonArray rules = new JsonArray();
        rules.add(rule);

        JsonObject spec = new JsonObject();
        spec.add("parentRefs", parentRefs);
        spec.add("rules", rules);

        JsonObject raw = new JsonObject();
        raw.addProperty("apiVersion", "gateway.networking.k8s.io/v1");
        raw.addProperty("kind", "HTTPRoute");
        raw.add("metadata", metadata);
        raw.add("spec", spec);
        return new DynamicKubernetesObject(raw);
    }

    private Lister<V1Endpoints> mockEndpointsLister() {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints endpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);
        return new Lister<>(endpointsIndexer);
    }

    private Lister<V1EndpointSlice> mockEndpointSliceLister() {
        return new Lister<>(mock(Indexer.class));
    }

    private Lister<V1Service> mockServiceLister() {
        return new Lister<>(mock(Indexer.class));
    }

    private Lister<DynamicKubernetesObject> mockReferenceGrantLister() {
        return new Lister<>(mock(Indexer.class));
    }
}
