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
import io.kubernetes.client.openapi.models.DiscoveryV1EndpointPort;
import io.kubernetes.client.openapi.models.V1Endpoint;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointConditions;
import io.kubernetes.client.openapi.models.V1EndpointSlice;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import io.kubernetes.client.openapi.models.V1ServicePortBuilder;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.HttpRouteParser;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.ArrayList;
import java.util.IntSummaryStatistics;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.IntStream;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/** HttpRouteParser Test. */
public final class HttpRouteParserTest {

    private static final String NAMESPACE = "test-ns";

    private static final String SERVICE_NAME = "test-service";

    private static final int SERVICE_PORT = 8189;

    @ParameterizedTest
    @CsvSource({"2m3s4ms, 500ms, 123004, 500", "0s, 1h, 0, 3600000", "1s, 0ms, 1000, 0",
        "1h, , 3600000, 3000", ", 1m, 0, 60000", ", , , 3000"})
    public void testTimeoutRuleValues(final String request, final String backend, final Long expectedRequest, final long expectedBackend) {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "timeouts", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        JsonObject timeouts = new JsonObject();
        if (Objects.nonNull(request)) {
            timeouts.addProperty("request", request);
        }
        if (Objects.nonNull(backend)) {
            timeouts.addProperty("backendRequest", backend);
        }
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().add("timeouts", timeouts);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        List<RuleData> rules = extractRules(parser.parse(route, List.of("one.example", "two.example")));
        Assertions.assertEquals(2, rules.size());
        for (RuleData rule : rules) {
            DivideRuleHandle handle = GsonUtils.getGson().fromJson(rule.getHandle(), DivideRuleHandle.class);
            Assertions.assertEquals(expectedRequest, handle.getRequestTimeout());
            Assertions.assertEquals(expectedBackend, handle.getTimeout());
            Assertions.assertEquals(3, handle.getRetry());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"-1s", "1.5s", "1d", "100000ms", "1h2m3s4ms5ms", ""})
    public void testMalformedDuration(final String value) {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "timeouts", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        JsonObject timeouts = new JsonObject();
        timeouts.addProperty("request", value);
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().add("timeouts", timeouts);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(route, List.of());
        Assertions.assertTrue(config.getRouteConfigList().isEmpty());
        Assertions.assertTrue(config.getRuleRejectionMessage().contains("rule 0: timeouts.request"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "123", "{\"request\":42}", "{\"backendRequest\":null}"})
    public void testInvalidTimeoutShape(final String value) {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "invalid", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().add("timeouts", JsonParser.parseString(value));
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(route, List.of());
        Assertions.assertTrue(config.getRouteConfigList().isEmpty());
        Assertions.assertNotNull(config.getRuleRejectionMessage());
    }

    @Test
    public void testFirstRejectedRuleProvidesStatusMessage() {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "invalid", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        JsonArray rules = route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules");
        JsonObject first = rules.get(0).getAsJsonObject();
        first.add("filters", JsonParser.parseString("[{}]"));
        JsonObject second = new JsonObject();
        second.addProperty("timeouts", false);
        rules.add(second);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        Assertions.assertEquals("rule 0: filters are not supported by ShenYu", parser.parse(route, List.of()).getRuleRejectionMessage());
        rules.remove(0);
        Assertions.assertEquals("rule 0: timeouts must be an object", parser.parse(route, List.of()).getRuleRejectionMessage());
    }

    /** Changing either budget must reach the generated Divide rule. */
    @Test
    public void testRouteHandleCarriesBothTimeoutsIndependently() {
        final HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "timeout-route", NAMESPACE,
                "shenyu-gateway", SERVICE_NAME, SERVICE_PORT, "/slow", "Exact", null, null);
        JsonObject timeouts = new JsonObject();
        timeouts.addProperty("request", "2s");
        timeouts.addProperty("backendRequest", "500ms");
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().add("timeouts", timeouts);

        String original = extractRules(parser.parse(route, List.of())).get(0).getHandle();
        timeouts.addProperty("request", "3s");
        String longerRequest = extractRules(parser.parse(route, List.of())).get(0).getHandle();
        Assertions.assertNotEquals(original, longerRequest, "Changing request must reach the rule");
        timeouts.addProperty("backendRequest", "1s");
        Assertions.assertNotEquals(longerRequest, extractRules(parser.parse(route, List.of())).get(0).getHandle(),
                "Changing backendRequest must reach the rule");
    }

    /** A backend attempt cannot have a larger budget than the enclosing finite request. */
    @Test
    public void testInvalidTimeoutPairDoesNotProgramRule() {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "timeout-route", NAMESPACE,
                "shenyu-gateway", SERVICE_NAME, SERVICE_PORT, "/slow", "Exact", null, null);
        JsonObject timeouts = new JsonObject();
        timeouts.addProperty("request", "1s");
        timeouts.addProperty("backendRequest", "1500ms");
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().add("timeouts", timeouts);

        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        Assertions.assertTrue(parser.parse(route, List.of()).getRouteConfigList().isEmpty(),
                "Rule with backendRequest > request must not be programmed");
    }

    /**
     * Test parse with path prefix match: the spec requires element-boundary matching
     * ({@code /api} matches {@code /api} and {@code /api/x} but not {@code /apix}), so the
     * prefix maps to an anchored regex, not a raw startsWith. Longer prefixes must sort
     * lower (higher precedence) than shorter ones and any exact path must outrank a prefix.
     */
    @Test
    public void testParseWithPathPrefix() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        List<SelectorData> selectors = extractSelectors(config);
        List<RuleData> rules = extractRules(config);
        Assertions.assertEquals(1, selectors.size());
        Assertions.assertEquals(1, rules.size());

        SelectorData selector = config.getRouteConfigList().get(0).getSelectorData();
        ConditionData pathCondition = firstRealCondition(selector.getConditionList());
        Assertions.assertEquals(ParamTypeEnum.URI.getName(), pathCondition.getParamType());
        Assertions.assertEquals(OperatorEnum.REGEX.getAlias(), pathCondition.getOperator());
        Assertions.assertEquals("^\\Q/api\\E(/.*)?$", pathCondition.getParamValue());
        // packed rank: no hostname (255), prefix 1026 - length ("/api" = 4), no method (1), 0 headers/queries (15), rule 0
        int expected = ((255 << 24) | ((1026 - "/api".length()) << 13) | (1 << 12) | (15 << 8) | (15 << 4)) ^ Integer.MIN_VALUE;
        Assertions.assertEquals(expected, selector.getSort());
    }

    /** Test parse with exact path match: EQ operator and the highest path precedence, outranking any prefix/regex/no-path match per the spec precedence rules. */
    @Test
    public void testParseWithExactPath() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api/v1/test", "Exact", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        SelectorData selector = config.getRouteConfigList().get(0).getSelectorData();
        ConditionData pathCondition = firstRealCondition(selector.getConditionList());
        Assertions.assertEquals(OperatorEnum.EQ.getAlias(), pathCondition.getOperator());
        int expected = ((255 << 24) | (1 << 12) | (15 << 8) | (15 << 4)) ^ Integer.MIN_VALUE;
        Assertions.assertEquals(expected, selector.getSort());
    }

    /** A rule without matches is the catch-all of the spec (equivalent to PathPrefix /). */
    @Test
    public void testParseWithRuleWithoutMatchesGetsMatchAllCondition() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api", "PathPrefix", null, null);
        httpRoute.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject()
                .remove("matches");
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertEquals(1, config.getRouteConfigList().size());
        SelectorData selector = config.getRouteConfigList().get(0).getSelectorData();
        for (ConditionData condition : selector.getConditionList()) {
            Assertions.assertEquals(ParamTypeEnum.URI.getName(), condition.getParamType());
            Assertions.assertEquals(OperatorEnum.STARTS_WITH.getAlias(), condition.getOperator());
            Assertions.assertEquals("/", condition.getParamValue());
        }
        // the rule's conditions stay unpadded: exactly the one match-all
        Assertions.assertEquals(1, config.getRouteConfigList().get(0).getRuleDataList().get(0)
                .getConditionDataList().size());
    }

    /** Every generated selector is padded to one fixed condition count so the data plane's condition-count-first tie-breaking cannot override the precedence-encoded sort. */
    @Test
    public void testSelectorConditionListsPaddedToFloor() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", new String[]{"example.com", "api.example.com"});
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of("example.com", "api.example.com"));

        for (IngressConfiguration routeConfig : config.getRouteConfigList()) {
            Assertions.assertEquals(36, routeConfig.getSelectorData().getConditionList().size(),
                    "selector condition lists must all be padded to the fixed floor");
        }
    }

    /** Wildcard hostnames are ranked by characters in the matching suffix, not by wildcard label count. */
    @Test
    public void testWildcardHostnamesRankByCharactersBeyondLabelClamp() {
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", new String[]{"*.a.b.c.d.e.com", "*.x.a.b.c.d.e.com"});
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of("*.a.b.c.d.e.com", "*.x.a.b.c.d.e.com"));

        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(2, selectors.size());
        SelectorData shorter = selectors.stream().filter(s -> hasHostname(s, "^([^.]+\\.)+a\\.b\\.c\\.d\\.e\\.com$")).findFirst().orElseThrow();
        SelectorData longer = selectors.stream().filter(s -> hasHostname(s, "^([^.]+\\.)+x\\.a\\.b\\.c\\.d\\.e\\.com$")).findFirst().orElseThrow();
        Assertions.assertTrue(longer.getSort() < shorter.getSort(),
                "the longer wildcard suffix must outrank the shorter one even when both have at least six labels");
    }

    /** The padding floor is above the CRD maximum (hostname + path + method + 16 headers + 16 query params), so a large match cannot escape sort precedence. */
    @Test
    public void testSelectorConditionFloorCoversCrdMaximum() {
        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api", "PathPrefix", new String[]{"example.com"});
        JsonArray matches = httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules")
                .get(0).getAsJsonObject().getAsJsonArray("matches");
        JsonObject largeMatch = matches.get(0).getAsJsonObject();
        largeMatch.addProperty("method", "GET");
        JsonArray headers = new JsonArray();
        for (int i = 0; i < 16; i++) {
            JsonObject header = new JsonObject();
            header.addProperty("name", "X-H" + i);
            header.addProperty("value", "v" + i);
            header.addProperty("type", "Exact");
            headers.add(header);
        }
        largeMatch.add("headers", headers);
        JsonArray queryParams = new JsonArray();
        for (int i = 0; i < 16; i++) {
            JsonObject query = new JsonObject();
            query.addProperty("name", "q" + i);
            query.addProperty("value", "v" + i);
            query.addProperty("type", "Exact");
            queryParams.add(query);
        }
        largeMatch.add("queryParams", queryParams);
        JsonObject simpleMatch = new JsonObject();
        JsonObject simplePath = new JsonObject();
        simplePath.addProperty("type", "PathPrefix");
        simplePath.addProperty("value", "/api");
        simpleMatch.add("path", simplePath);
        matches.add(simpleMatch);
        JsonObject secondRule = httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules")
                .get(0).getAsJsonObject().deepCopy();
        secondRule.getAsJsonArray("matches").remove(0);
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").add(secondRule);

        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of("example.com"));
        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(3, selectors.size());
        for (SelectorData selector : selectors) {
            Assertions.assertEquals(36, selector.getConditionList().size(),
                    "every selector, including the 35-condition match, must be padded to the floor above the CRD maximum");
        }
        SelectorData large = selectors.stream().filter(s -> s.getConditionList().stream()
                .filter(c -> ParamTypeEnum.HEADER.getName().equals(c.getParamType())).count() == 16).findFirst().orElseThrow();
        SelectorData simple = selectors.stream().filter(s -> s.getConditionList().stream()
                .noneMatch(c -> ParamTypeEnum.HEADER.getName().equals(c.getParamType()))).findFirst().orElseThrow();
        Assertions.assertTrue(large.getSort() < simple.getSort(),
                "sort precedence must still decide when the condition counts are equal");
    }

    private boolean hasHostname(final SelectorData selector, final String regex) {
        return selector.getConditionList().stream().anyMatch(c -> ParamTypeEnum.DOMAIN.getName().equals(c.getParamType())
                && regex.equals(c.getParamValue()));
    }

    /**
     * Gateway API precedence: for equal paths, a match carrying an HTTP method outranks a
     * match with more header conditions — the sort must encode this independently of the
     * raw condition count (which the padding equalizes anyway).
     */
    @Test
    public void testMethodPresenceOutranksHeaderCount() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        final HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api", "PathPrefix", "X-Header", "test-value");
        final JsonArray matches = httpRoute.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("matches");
        JsonObject secondHeader = new JsonObject();
        secondHeader.addProperty("name", "X-Other");
        secondHeader.addProperty("value", "other");
        secondHeader.addProperty("type", "Exact");
        matches.get(0).getAsJsonObject().getAsJsonArray("headers").add(secondHeader);
        JsonObject methodMatchPath = new JsonObject();
        methodMatchPath.addProperty("type", "PathPrefix");
        methodMatchPath.addProperty("value", "/api");
        JsonObject methodMatch = new JsonObject();
        methodMatch.add("path", methodMatchPath);
        methodMatch.addProperty("method", "GET");
        matches.add(methodMatch);

        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());
        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(2, selectors.size());
        SelectorData methodSelector = selectors.stream()
                .filter(s -> s.getConditionList().stream().anyMatch(c -> ParamTypeEnum.REQUEST_METHOD.getName().equals(c.getParamType())))
                .findFirst().orElseThrow();
        SelectorData headerSelector = selectors.stream()
                .filter(s -> s.getConditionList().stream().filter(c -> ParamTypeEnum.HEADER.getName().equals(c.getParamType())).count() == 2)
                .findFirst().orElseThrow();
        // lower sort wins on the data plane
        Assertions.assertTrue(methodSelector.getSort() < headerSelector.getSort(),
                "a method match must outrank a two-header match for equal paths");
    }

    @Test
    public void testFirstRuleWinsFullPrecedenceTie() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api", "PathPrefix", null, null);
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules")
                .add(httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules")
                        .get(0).getAsJsonObject().deepCopy());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());
        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(2, selectors.size());
        Assertions.assertTrue(selectors.get(0).getSort() < selectors.get(1).getSort(),
                "the first rule must win a full precedence tie");
    }

    @Test
    public void testLongerPrefixOutranksBeyondTwelveCharacters() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/verylongapiprefix", "PathPrefix", null, null);
        JsonObject longerRule = httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules")
                .get(0).getAsJsonObject().deepCopy();
        longerRule.getAsJsonArray("matches").get(0).getAsJsonObject()
                .getAsJsonObject("path").addProperty("value", "/verylongapiprefix/more");
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").add(longerRule);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());
        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(2, selectors.size());
        Assertions.assertTrue(selectors.get(1).getSort() < selectors.get(0).getSort(),
                "the longer prefix must outrank the shorter one beyond the old 12-char cap");
    }

    /** Test parse with hostname conditions. Each hostname should generate a separate selector+rule (one hostname per selector). */
    @Test
    public void testParseWithHostnames() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", new String[]{"example.com", "api.example.com"});
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of("example.com", "api.example.com"));

        List<IngressConfiguration> routeConfigs = config.getRouteConfigList();
        Assertions.assertEquals(2, routeConfigs.size());

        for (IngressConfiguration routeConfig : routeConfigs) {
            List<ConditionData> conditions = routeConfig.getSelectorData().getConditionList();
            long hostConditions = conditions.stream()
                    .filter(c -> ParamTypeEnum.DOMAIN.getName().equals(c.getParamType()))
                    .count();
            Assertions.assertEquals(1, hostConditions);

            long pathConditions = conditions.stream()
                    .filter(c -> ParamTypeEnum.URI.getName().equals(c.getParamType()))
                    .filter(c -> !isPadding(c))
                    .count();
            Assertions.assertEquals(1, pathConditions);
        }
    }

    /**
     * Test that exact hostnames use EQ and wildcard hostnames use REGEX with an anchored
     * suffix-match regex: per the Gateway API spec {@code *.example.com} matches
     * {@code test.example.com} and {@code foo.test.example.com} but not {@code example.com}.
     */
    @Test
    public void testParseWithWildcardHostname() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", new String[]{"*.example.com"});
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of("*.example.com"));

        List<ConditionData> domainConditions = config.getRouteConfigList().stream()
                .flatMap(rc -> rc.getSelectorData().getConditionList().stream())
                .filter(c -> ParamTypeEnum.DOMAIN.getName().equals(c.getParamType()))
                .toList();
        Assertions.assertEquals(1, domainConditions.size());

        ConditionData wildcardCondition = domainConditions.get(0);
        Assertions.assertEquals(OperatorEnum.REGEX.getAlias(), wildcardCondition.getOperator());
        Assertions.assertEquals("^([^.]+\\.)+example\\.com$", wildcardCondition.getParamValue());
    }

    /** Test parse with header match. */
    @Test
    public void testParseWithHeaderMatch() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", "X-Custom-Header", "test-value");
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        List<ConditionData> conditions = config.getRouteConfigList().get(0).getSelectorData().getConditionList();
        long headerConditions = conditions.stream()
                .filter(c -> ParamTypeEnum.HEADER.getName().equals(c.getParamType()))
                .count();
        Assertions.assertEquals(1, headerConditions);

        ConditionData headerCondition = conditions.stream()
                .filter(c -> ParamTypeEnum.HEADER.getName().equals(c.getParamType()))
                .findFirst().orElse(null);
        Assertions.assertNotNull(headerCondition);
        Assertions.assertEquals("X-Custom-Header", headerCondition.getParamName());
        Assertions.assertEquals("test-value", headerCondition.getParamValue());
        Assertions.assertEquals(OperatorEnum.EQ.getAlias(), headerCondition.getOperator());
    }

    /** A method match must produce a req_method/EQ condition instead of being silently dropped: dropping it would widen the selector to match requests of any method. */
    @Test
    public void testParseWithMethodMatch() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", null, null);
        httpRoute.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("matches").get(0).getAsJsonObject()
                .addProperty("method", "GET");
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        ConditionData methodCondition = config.getRouteConfigList().get(0).getSelectorData().getConditionList().stream()
                .filter(c -> ParamTypeEnum.REQUEST_METHOD.getName().equals(c.getParamType()))
                .findFirst().orElse(null);
        Assertions.assertNotNull(methodCondition);
        Assertions.assertEquals(OperatorEnum.EQ.getAlias(), methodCondition.getOperator());
        Assertions.assertEquals("GET", methodCondition.getParamValue());
    }

    /** Test parse with query param match. */
    @Test
    public void testParseWithQueryParam() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRouteWithQueryParams(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", "debug", "true", "Exact");
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        List<ConditionData> conditions = config.getRouteConfigList().get(0).getSelectorData().getConditionList();
        long queryConditions = conditions.stream()
                .filter(c -> ParamTypeEnum.QUERY.getName().equals(c.getParamType()))
                .count();
        Assertions.assertEquals(1, queryConditions);

        ConditionData queryCondition = conditions.stream()
                .filter(c -> ParamTypeEnum.QUERY.getName().equals(c.getParamType()))
                .findFirst().orElse(null);
        Assertions.assertNotNull(queryCondition);
        Assertions.assertEquals("debug", queryCondition.getParamName());
        Assertions.assertEquals("true", queryCondition.getParamValue());
    }

    /** A backendRef with an explicit weight mixed with one that omits it must resolve to the spec default 1 (9:1), not to an arbitrary parser default like 100 (9:100). */
    @Test
    public void testMixedExplicitAndDefaultBackendRefWeights() {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", null, null);
        JsonArray backendRefs = httpRoute.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject().getAsJsonArray("backendRefs");
        backendRefs.get(0).getAsJsonObject().addProperty("weight", 9);
        JsonObject unweighted = new JsonObject();
        unweighted.addProperty("name", SERVICE_NAME);
        unweighted.addProperty("port", 8080);
        backendRefs.add(unweighted);

        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(1, selectors.size());

        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(selectors.get(0).getHandle(), DivideUpstream.class);
        // Each backendRef fans out to the 2 addresses of the mocked Endpoints. The common
        // scale factor is 2 (lifts the weight-1 backend's per-endpoint share to 1), so the
        // per-endpoint weights are 9 and 1 and the backend totals keep the declared 9:1
        // ratio (18:2) regardless of replica counts.
        Assertions.assertEquals(4, upstreams.size());
        Assertions.assertEquals(9, upstreams.get(0).getWeight());
        Assertions.assertEquals(9, upstreams.get(1).getWeight());
        Assertions.assertEquals(1, upstreams.get(2).getWeight());
        Assertions.assertEquals(1, upstreams.get(3).getWeight());
    }

    /** A Service's share must not change as either backend scales. */
    @ParameterizedTest
    @CsvSource({"2, 2, 1, 1", "2, 3, 1, 1", "3, 2, 1, 1", "2, 3, 9, 1", "4, 6, 2, 3", "2, 3, 0, 1",
        // 4295 * 499950 fits in an int, but rounding the unreduced scale up to 2148 would overflow.
        "4295, 1, 2, 999900"})
    public void testBackendWeightsAcrossReplicaCounts(final int firstCount, final int secondCount,
                                                      final int firstWeight, final int secondWeight) {
        List<DivideUpstream> upstreams = weightedUpstreams(firstCount, secondCount, firstWeight, secondWeight, 0);
        long firstTotal = backendWeight(upstreams, "10.0.", firstWeight == 0 ? 0 : firstCount, 0);
        long secondTotal = backendWeight(upstreams, "10.1.", secondCount, 0);
        Assertions.assertEquals(firstTotal * secondWeight, secondTotal * firstWeight);
    }

    /** A single endpoint with weight 1,000,000 caps the scale at 2147 for both backends. */
    @ParameterizedTest
    @ValueSource(ints = {2147, 2148})
    public void testBackendWeightAtAndBeyondScaleLimit(final int count) {
        List<DivideUpstream> upstreams = weightedUpstreams(count, 1, 1, 1_000_000, 0);
        Assertions.assertEquals(count, backendWeight(upstreams, "10.0.", count, 0));
        Assertions.assertEquals(2_147_000_000L, backendWeight(upstreams, "10.1.", 1, 0));
    }

    /** The fail target can limit the scale unless all three weights share a common factor. */
    @ParameterizedTest
    @CsvSource({"1, 1000000, 1", "2, 999999, 1", "2, 1000000, 0"})
    public void testLargeInvalidShareKeepsBackendProportions(final int weight, final int missingWeight, final int maxSpread) {
        List<DivideUpstream> upstreams = weightedUpstreams(47, 53, weight, weight, missingWeight);
        long firstTotal = backendWeight(upstreams, "10.0.", 47, maxSpread);
        long secondTotal = backendWeight(upstreams, "10.1.", 53, maxSpread);
        List<DivideUpstream> failed = upstreams.stream().filter(u -> "127.0.0.1:1".equals(u.getUpstreamUrl())).toList();
        Assertions.assertEquals(1, failed.size());
        Assertions.assertEquals(firstTotal, secondTotal);
        Assertions.assertEquals(firstTotal * missingWeight, (long) failed.get(0).getWeight() * weight);
    }

    private List<DivideUpstream> weightedUpstreams(final int firstCount, final int secondCount,
                                                  final int firstWeight, final int secondWeight, final int missingWeight) {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, SERVICE_PORT, "/test", "Exact", null, null);
        JsonArray refs = route.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject().getAsJsonArray("backendRefs");
        JsonObject first = refs.get(0).getAsJsonObject();
        first.addProperty("weight", firstWeight);
        JsonObject second = first.deepCopy();
        second.addProperty("name", "canary");
        second.addProperty("weight", secondWeight);
        refs.add(second);
        if (missingWeight > 0) {
            JsonObject missing = first.deepCopy();
            missing.addProperty("name", "missing-service");
            missing.addProperty("weight", missingWeight);
            refs.add(missing);
        }

        List<V1EndpointSlice> slices = new ArrayList<>();
        addBackendSlices(slices, SERVICE_NAME, "10.0.", firstCount);
        addBackendSlices(slices, "canary", "10.1.", secondCount);
        HttpRouteParser parser = sliceParser(slices, NAMESPACE, mockEndpointsLister(), mockServiceLister());
        ShenyuMemoryConfig config = parser.parse(route, List.of());
        Assertions.assertEquals(missingWeight == 0, config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance().fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals((firstWeight == 0 ? 0 : firstCount) + secondCount + (missingWeight == 0 ? 0 : 1), upstreams.size());
        return upstreams;
    }

    private void addBackendSlices(final List<V1EndpointSlice> slices, final String service, final String prefix, final int count) {
        for (int start = 0; start < count; start += 100) {
            String subnet = prefix + start / 100 + ".";
            List<V1Endpoint> endpoints = IntStream.rangeClosed(1, Math.min(100, count - start))
                    .mapToObj(i -> new V1Endpoint().addresses(List.of(subnet + i)).conditions(new V1EndpointConditions().ready(true)))
                    .toList();
            slices.add(buildEndpointSlice(service + "-" + start, service, "http", SERVICE_PORT, "IPv4", endpoints));
        }
    }

    private long backendWeight(final List<DivideUpstream> upstreams, final String prefix, final int expectedCount, final int maxSpread) {
        IntSummaryStatistics weights = upstreams.stream().filter(u -> u.getUpstreamUrl().startsWith(prefix))
                .mapToInt(DivideUpstream::getWeight).summaryStatistics();
        Assertions.assertEquals(expectedCount, weights.getCount());
        if (expectedCount > 0) {
            Assertions.assertTrue(weights.getMin() > 0);
            Assertions.assertTrue(weights.getMax() - weights.getMin() <= maxSpread, weights::toString);
        }
        return weights.getSum();
    }

    /** The root prefix {@code /} is the spec's catch-all and must match every absolute path. */
    @Test
    public void testParseWithRootPathPrefixMatchesEveryPath() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        ConditionData pathCondition = config.getRouteConfigList().get(0).getSelectorData().getConditionList().get(0);
        Assertions.assertEquals(OperatorEnum.REGEX.getAlias(), pathCondition.getOperator());
        Assertions.assertEquals("^/.*$", pathCondition.getParamValue());
        Assertions.assertTrue(java.util.regex.Pattern.compile(pathCondition.getParamValue()).matcher("/order").matches(),
                "root prefix must match ordinary paths like /order");
    }

    /** A backendRef whose kind is Service but whose group names a foreign API group must be reported InvalidKind, not resolved against an unrelated core Service of the same name. */
    @Test
    public void testBackendRefWithForeignGroupIsInvalidKind() {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", null, null);
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("backendRefs").get(0).getAsJsonObject().addProperty("group", "example.com");

        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        Assertions.assertEquals("InvalidKind", config.getUnresolvedReason());
    }

    /**
     * The spec's 500-for-invalid-share rule: a rule mixing one valid and one invalid
     * (default weight 1 each) backendRef keeps the valid upstreams routable and adds a
     * fail-target upstream carrying exactly the invalid share — here 50/50, per the spec's
     * "two equal backends, one invalid, 50 percent must receive a 500" example.
     */
    @Test
    public void testInvalidWeightedShareBecomesFailTargetNotFailClosed() {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", null, null);
        JsonObject brokenBackend = new JsonObject();
        brokenBackend.addProperty("name", "missing-service");
        brokenBackend.addProperty("port", 8080);
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("backendRefs").add(brokenBackend);

        // first backend resolves to 10.0.0.1/2, second has no endpoints
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        List<SelectorData> selectors = extractSelectors(config);
        Assertions.assertEquals(1, selectors.size(), "mixed rule must still program its selector");
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(selectors.get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(3, upstreams.size());

        List<DivideUpstream> valid = upstreams.stream()
                .filter(u -> !"127.0.0.1:1".equals(u.getUpstreamUrl())).toList();
        List<DivideUpstream> failTargets = upstreams.stream()
                .filter(u -> "127.0.0.1:1".equals(u.getUpstreamUrl())).toList();
        Assertions.assertEquals(2, valid.size(), "valid backends must stay routable");
        Assertions.assertEquals(1, failTargets.size(), "the invalid share must map to one fail target");

        int validWeight = valid.stream().mapToInt(DivideUpstream::getWeight).sum();
        Assertions.assertEquals(validWeight, failTargets.get(0).getWeight(),
                "equal weights (1:1) must split traffic 50/50 between valid and fail target");
    }

    /**
     * When every weighted backendRef is invalid the fail target carries the whole traffic:
     * all matching requests receive a 500 (spec: all-invalid rule with no filters MUST
     * return 500) instead of the selector silently matching nothing.
     */
    @Test
    public void testAllBackendsInvalidRoutesWholeShareToFailTarget() {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", null, null);
        httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("backendRefs").get(0).getAsJsonObject()
                .addProperty("name", "missing-service");

        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(1, upstreams.size());
        Assertions.assertEquals("127.0.0.1:1", upstreams.get(0).getUpstreamUrl());
    }

    /** A multi-port Service is resolved through its spec: the backendRef port selects spec.ports[], whose numeric targetPort is the pod port. */
    @Test
    public void testServiceTargetPortMapping() {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .addNewPort().withName("web").withPort(8080).and()
                        .addNewPort().withName("tls").withPort(8443).and()
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);

        Indexer<V1Service> serviceIndexer = mock(Indexer.class);
        V1Service service = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec()
                .addToPorts(new V1ServicePortBuilder().withName("http").withPort(80)
                        .withNewTargetPort(8080).build())
                .addToPorts(new V1ServicePortBuilder().withName("https").withPort(443)
                        .withNewTargetPort(8443).build())
                .endSpec()
                .build();
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(service);

        HttpRouteParser parser = new HttpRouteParser(new Lister<>(endpointsIndexer), mockEndpointSliceLister(), new Lister<>(serviceIndexer), mockReferenceGrantLister());
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, 80,
                "/**", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(1, upstreams.size());
        Assertions.assertEquals("10.0.0.1:8080", upstreams.get(0).getUpstreamUrl(),
                "service port 80 must map to its targetPort 8080");
    }

    /** Deterministic ID: parsing the same HTTPRoute twice must yield identical selector/rule IDs. */
    @Test
    public void testSelectorAndRuleIdsAreStableAcrossParses() {
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRouteWithHostnames(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/**", "PathPrefix", new String[]{"example.com", "api.example.com"});

        ShenyuMemoryConfig first = parser.parse(httpRoute, List.of("example.com", "api.example.com"));
        List<String> firstSelectorIds = first.getRouteConfigList().stream()
                .map(rc -> rc.getSelectorData().getId()).toList();
        List<String> firstRuleIds = first.getRouteConfigList().stream()
                .flatMap(rc -> rc.getRuleDataList().stream()).map(r -> r.getId()).toList();

        ShenyuMemoryConfig second = parser.parse(httpRoute, List.of("example.com", "api.example.com"));
        List<String> secondSelectorIds = second.getRouteConfigList().stream()
                .map(rc -> rc.getSelectorData().getId()).toList();
        List<String> secondRuleIds = second.getRouteConfigList().stream()
                .flatMap(rc -> rc.getRuleDataList().stream()).map(r -> r.getId()).toList();

        Assertions.assertEquals(firstSelectorIds, secondSelectorIds, "selector IDs must be deterministic");
        Assertions.assertEquals(firstRuleIds, secondRuleIds, "rule IDs must be deterministic");
    }

    /** Rule-level RequestHeaderModifier maps set/add/remove onto the request plugin handle next to the divide rule. */
    @Test
    public void testRequestHeaderModifierTranslatesToRequestPlugin() {
        DynamicKubernetesObject route = routeWithFilter("[{\"type\":\"RequestHeaderModifier\",\"requestHeaderModifier\":{"
                + "\"set\":[{\"name\":\"X-Header-Set\",\"value\":\"set-overwrites-values\"}],"
                + "\"add\":[{\"name\":\"X-Header-Add\",\"value\":\"add-appends-values\"}],"
                + "\"remove\":[\"X-Header-Remove\"]}}]", false);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertNull(config.getRuleRejectionMessage());
        Assertions.assertEquals(2, config.getRouteConfigList().size());
        IngressConfiguration divideConfig = config.getRouteConfigList().stream()
                .filter(rc -> "divide".equals(rc.getSelectorData().getPluginName())).findFirst().orElseThrow();
        IngressConfiguration requestConfig = config.getRouteConfigList().stream()
                .filter(rc -> "request".equals(rc.getSelectorData().getPluginName())).findFirst().orElseThrow();
        Assertions.assertEquals(String.valueOf(PluginEnum.REQUEST.getCode()), requestConfig.getSelectorData().getPluginId());
        Assertions.assertEquals(divideConfig.getSelectorData().getSort(), requestConfig.getSelectorData().getSort());
        Assertions.assertEquals(divideConfig.getSelectorData().getConditionList().size(),
                requestConfig.getSelectorData().getConditionList().size());
        RuleData requestRule = requestConfig.getRuleDataList().get(0);
        Assertions.assertEquals("request", requestRule.getPluginName());
        RequestHandle handle = GsonUtils.getInstance().fromJson(requestRule.getHandle(), RequestHandle.class);
        Assertions.assertEquals(Boolean.TRUE, handle.getDeferHeaderModification());
        Assertions.assertEquals("set-overwrites-values", handle.getHeader().getSetHeaders().get("X-Header-Set"));
        Assertions.assertEquals("add-appends-values", handle.getHeader().getAddHeaders().get("X-Header-Add"));
        Assertions.assertEquals(Set.of("X-Header-Remove"), handle.getHeader().getRemoveHeaderKeys());
    }

    /** RequestRedirect hostname and status code map onto the redirect plugin without backendRefs. */
    @Test
    public void testRequestRedirectHostAndStatusTranslatesToRedirectPlugin() {
        DynamicKubernetesObject route = routeWithFilter("[{\"type\":\"RequestRedirect\","
                + "\"requestRedirect\":{\"hostname\":\"example.org\",\"statusCode\":301}}]", true);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertNull(config.getRuleRejectionMessage());
        Assertions.assertEquals(1, config.getRouteConfigList().size());
        IngressConfiguration redirectConfig = config.getRouteConfigList().get(0);
        Assertions.assertEquals("redirect", redirectConfig.getSelectorData().getPluginName());
        RuleData rule = redirectConfig.getRuleDataList().get(0);
        Assertions.assertEquals("redirect", rule.getPluginName());
        RedirectHandle handle = GsonUtils.getInstance().fromJson(rule.getHandle(), RedirectHandle.class);
        Assertions.assertEquals(301, handle.getHttpStatusCode());
        Assertions.assertEquals("http://example.org/host-and-status", handle.getRedirectURI());
    }

    /** RequestRedirect defaults and scheme/port/path fields produce the expected Location URI. */
    @Test
    public void testRequestRedirectFieldsBuildRedirectUri() {
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\"}}]",
                "http://example.org/host-and-status", 302);
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"scheme\":\"https\","
                + "\"hostname\":\"example.org\",\"port\":8443,\"statusCode\":308,"
                + "\"path\":{\"type\":\"ReplaceFullPath\",\"replaceFullPath\":\"/new\"}}}]",
                "https://example.org:8443/new", 308);
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"scheme\":\"https\","
                + "\"hostname\":\"example.org\",\"port\":443}}]",
                "https://example.org/host-and-status", 302);
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"scheme\":\"http\","
                + "\"hostname\":\"example.org\",\"port\":80}}]",
                "http://example.org/host-and-status", 302);
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\","
                + "\"port\":8080}}]", "http://example.org:8080/host-and-status", 302);
        assertRedirect("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\","
                + "\"path\":{\"type\":\"ReplacePrefixMatch\",\"replacePrefixMatch\":\"/new\"}}}]",
                "http://example.org/new", 302);
    }

    /** A redirect rule without matches keeps the root path in the static Location URI. */
    @Test
    public void testRequestRedirectWithoutMatchesUsesRootPath() {
        DynamicKubernetesObject route = routeWithFilter("[{\"type\":\"RequestRedirect\","
                + "\"requestRedirect\":{\"hostname\":\"example.org\"}}]", true);
        route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject().remove("matches");
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertNull(config.getRuleRejectionMessage());
        RedirectHandle handle = GsonUtils.getInstance().fromJson(
                config.getRouteConfigList().get(0).getRuleDataList().get(0).getHandle(), RedirectHandle.class);
        Assertions.assertEquals("http://example.org/", handle.getRedirectURI());
    }

    /** Unsupported or malformed filters reject the rule with UnsupportedValue and program nothing for it. */
    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "[{\"type\":\"URLRewrite\",\"urlRewrite\":{}}]|filter URLRewrite is not supported by ShenYu|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\"}}]|must not be used together with backendRefs|false",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"statusCode\":302}}]|hostname is required|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\",\"statusCode\":304}}]|statusCode|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\",\"scheme\":\"ftp\"}}]|scheme|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\",\"port\":70000}}]|port|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\",\"path\":{\"type\":\"ReplaceFullPath\"}}}]|replaceFullPath|true",
        "[{\"type\":\"RequestRedirect\",\"requestRedirect\":{\"hostname\":\"example.org\",\"path\":{\"type\":\"Bogus\"}}}]|path.type|true",
        "[{\"type\":\"RequestHeaderModifier\"}]|requestHeaderModifier must be an object|true",
        "[{\"type\":\"RequestHeaderModifier\",\"requestHeaderModifier\":{\"set\":[{\"name\":\"X\"}]}}]|require name and value|true",
        "[{\"type\":\"RequestHeaderModifier\",\"requestHeaderModifier\":{}},{\"type\":\"RequestHeaderModifier\",\"requestHeaderModifier\":{}}]|duplicate RequestHeaderModifier|true"
    })
    public void testUnsupportedOrMalformedFiltersRejectRule(final String filterJson, final String expectedMessage,
                                                            final boolean removeBackendRefs) {
        DynamicKubernetesObject route = routeWithFilter(filterJson, removeBackendRefs);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertTrue(config.getRouteConfigList().isEmpty());
        Assertions.assertNotNull(config.getRuleRejectionMessage());
        Assertions.assertTrue(config.getRuleRejectionMessage().contains(expectedMessage),
                "unexpected rejection message: " + config.getRuleRejectionMessage());
    }

    /** ReplacePrefixMatch requires exactly one explicit PathPrefix match. */
    @Test
    public void testReplacePrefixMatchRequiresSinglePathPrefixMatch() {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "redirect-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, SERVICE_PORT, "/old", "Exact", null, null);
        JsonObject rule = route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject();
        rule.remove("backendRefs");
        rule.add("filters", JsonParser.parseString("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{"
                + "\"hostname\":\"example.org\",\"path\":{\"type\":\"ReplacePrefixMatch\",\"replacePrefixMatch\":\"/new\"}}}]"));
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertTrue(config.getRouteConfigList().isEmpty());
        Assertions.assertTrue(config.getRuleRejectionMessage().contains("exactly one PathPrefix match"));
    }

    /** Redirect without a path modifier cannot represent a RegularExpression matched path statically. */
    @Test
    public void testRedirectWithRegexPathWithoutPathModifierIsRejected() {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "redirect-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, SERVICE_PORT, "/old.*", "RegularExpression", null, null);
        JsonObject rule = route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject();
        rule.remove("backendRefs");
        rule.add("filters", JsonParser.parseString("[{\"type\":\"RequestRedirect\",\"requestRedirect\":{"
                + "\"hostname\":\"example.org\"}}]"));
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertTrue(config.getRouteConfigList().isEmpty());
        Assertions.assertTrue(config.getRuleRejectionMessage().contains("RegularExpression path match"));
    }

    /** Empty RequestHeaderModifier adds no request plugin config. */
    @Test
    public void testEmptyRequestHeaderModifierEmitsOnlyDivideConfig() {
        DynamicKubernetesObject route = routeWithFilter("[{\"type\":\"RequestHeaderModifier\","
                + "\"requestHeaderModifier\":{}}]", false);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertNull(config.getRuleRejectionMessage());
        Assertions.assertEquals(1, config.getRouteConfigList().size());
        Assertions.assertEquals("divide", config.getRouteConfigList().get(0).getSelectorData().getPluginName());
    }

    private void assertRedirect(final String filterJson, final String expectedUri, final int expectedStatus) {
        DynamicKubernetesObject route = routeWithFilter(filterJson, true);
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());
        ShenyuMemoryConfig config = parser.parse(route, List.of());

        Assertions.assertNull(config.getRuleRejectionMessage());
        RedirectHandle handle = GsonUtils.getInstance().fromJson(
                config.getRouteConfigList().get(0).getRuleDataList().get(0).getHandle(), RedirectHandle.class);
        Assertions.assertEquals(expectedUri, handle.getRedirectURI());
        Assertions.assertEquals(expectedStatus, handle.getHttpStatusCode());
    }

    private DynamicKubernetesObject routeWithFilter(final String filterJson, final boolean removeBackendRefs) {
        DynamicKubernetesObject route = buildHTTPRoute(NAMESPACE, "filter-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, SERVICE_PORT, "/host-and-status", "PathPrefix", null, null);
        JsonObject rule = route.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject();
        rule.add("filters", JsonParser.parseString(filterJson));
        if (removeBackendRefs) {
            rule.remove("backendRefs");
        }
        return route;
    }

    /** EndpointSlices labelled with the Service name resolve ready backends and named targetPorts without an Endpoints object. */
    @Test
    public void testEndpointSliceResolvesBackendsAndNamedTargetPort() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-abc", SERVICE_NAME, "http", 8080,
                List.of("10.0.0.5"), null);
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, new Lister<>(mock(Indexer.class)),
                serviceListerWithTargetPort("http", 80, "http"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(1, upstreams.size());
        Assertions.assertEquals("10.0.0.5:8080", upstreams.get(0).getUpstreamUrl());
    }

    /** Kubernetes names an endpoint port after the Service port, not after the pod port that the named targetPort refers to. */
    @Test
    public void testNamedTargetPortIsResolvedByTheServicePortName() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-abc", SERVICE_NAME, "http", 8080,
                List.of("10.0.0.5"), Boolean.TRUE);
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, new Lister<>(mock(Indexer.class)),
                serviceListerWithTargetPort("http", 80, "web"));

        Assertions.assertEquals(List.of("10.0.0.5:8080"), resolvedUpstreamUrls(parser));
    }

    /** The name of the pod port may also be the name of another Service port, which must not be selected. */
    @Test
    public void testNamedTargetPortDoesNotSelectAnotherServicePort() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-abc", SERVICE_NAME, "http", 8080,
                List.of("10.0.0.5"), Boolean.TRUE);
        DiscoveryV1EndpointPort management = new DiscoveryV1EndpointPort();
        management.setName("web");
        management.setPort(9090);
        slice.setPorts(List.of(slice.getPorts().get(0), management));
        Lister<V1Service> serviceLister = serviceListerWithPorts(
                new V1ServicePortBuilder().withName("http").withPort(80).withNewTargetPort("web").build(),
                new V1ServicePortBuilder().withName("web").withPort(90).withNewTargetPort("management").build());
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, new Lister<>(mock(Indexer.class)), serviceLister);

        Assertions.assertEquals(List.of("10.0.0.5:8080"), resolvedUpstreamUrls(parser));
    }

    /** A Service with a single port may leave its name out, and then the endpoint port has no name either. */
    @Test
    public void testNamedTargetPortOfAnUnnamedServicePort() {
        Assertions.assertEquals(List.of("10.0.0.5:8080"), resolvedUpstreamUrls(endpointsParser(null)));
    }

    /** The Endpoints of a Service carry the name of its port, as the slices do. */
    @Test
    public void testNamedTargetPortIsResolvedByTheServicePortNameOfEndpoints() {
        Assertions.assertEquals(List.of("10.0.0.5:8080"), resolvedUpstreamUrls(endpointsParser("http")));
    }

    private HttpRouteParser endpointsParser(final String servicePortName) {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.5"))
                        .addNewPort().withName(servicePortName).withPort(8080).and()
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);
        return new HttpRouteParser(new Lister<>(endpointsIndexer), mockEndpointSliceLister(),
                serviceListerWithTargetPort(servicePortName, 80, "web"), mockReferenceGrantLister());
    }

    /** Multiple slices are merged; unready endpoints are skipped while ready addresses from other slices are kept. */
    @Test
    public void testEndpointSliceMergesMultipleSlicesAndSkipsUnreadyEndpoints() {
        V1EndpointSlice unready = buildEndpointSlice("test-service-a", SERVICE_NAME, "web", 8081,
                List.of("10.0.0.1"), Boolean.FALSE);
        V1EndpointSlice ready = buildEndpointSlice("test-service-b", SERVICE_NAME, "web", 8081,
                List.of("10.0.0.2", "10.0.0.3"), Boolean.TRUE);
        HttpRouteParser parser = sliceParser(List.of(unready, ready), NAMESPACE, new Lister<>(mock(Indexer.class)),
                serviceListerWithTargetPort("web", 80, "web"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(List.of("10.0.0.2:8081", "10.0.0.3:8081"),
                upstreams.stream().map(DivideUpstream::getUpstreamUrl).toList());
    }

    /** Existing slices are authoritative: an unready slice does not fall back to a stale ready Endpoints object. */
    @Test
    public void testEndpointSliceIsAuthoritativeOverEndpoints() {
        V1EndpointSlice unready = buildEndpointSlice("test-service-a", SERVICE_NAME, "http", 8080,
                List.of("10.0.0.1"), Boolean.FALSE);
        Lister<V1Endpoints> endpointsLister = mockEndpointsLister();
        HttpRouteParser parser = sliceParser(List.of(unready), NAMESPACE, endpointsLister,
                serviceListerWithTargetPort("http", 80, "http"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        Assertions.assertEquals("BackendNotFound", config.getUnresolvedReason());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertTrue(upstreams.stream().noneMatch(upstream -> "10.0.0.1:8080".equals(upstream.getUpstreamUrl())
                || upstream.getUpstreamUrl().startsWith("10.0.0.1:")));
    }

    /** A named targetPort absent from the slice ports reports BackendNotFound. */
    @Test
    public void testEndpointSliceMissingNamedTargetPortIsBackendNotFound() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-a", SERVICE_NAME, "web", 8080,
                List.of("10.0.0.1"), Boolean.TRUE);
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, new Lister<>(mock(Indexer.class)),
                serviceListerWithTargetPort("http", 80, "http"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        Assertions.assertEquals("BackendNotFound", config.getUnresolvedReason());
    }

    /** Slices labelled for another Service are ignored, so the legacy Endpoints fallback still resolves the backend. */
    @Test
    public void testEndpointSliceLabelFilterFallsBackToEndpoints() {
        V1EndpointSlice otherService = buildEndpointSlice("other-service-a", "other-service", "http", 9090,
                List.of("10.9.9.9"), Boolean.TRUE);
        HttpRouteParser parser = sliceParser(List.of(otherService), NAMESPACE, mockEndpointsLister(), mockServiceLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertTrue(upstreams.stream().anyMatch(upstream -> upstream.getUpstreamUrl().startsWith("10.0.0.1:")));
    }

    /** IPv6 EndpointSlice addresses are bracketed in the upstream host:port authority. */
    @Test
    public void testEndpointSliceIPv6AddressesAreBracketed() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-abc", SERVICE_NAME, "http", 8080,
                List.of("2001:db8::1", "2001:db8::2"), Boolean.TRUE, "IPv6");
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, new Lister<>(mock(Indexer.class)),
                serviceListerWithTargetPort("http", 80, "http"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(List.of("[2001:db8::1]:8080", "[2001:db8::2]:8080"),
                upstreams.stream().map(DivideUpstream::getUpstreamUrl).toList());
    }

    /** Slices with an addressType other than IPv4/IPv6 are skipped and reported as unresolved instead of emitted as raw hosts. */
    @Test
    public void testEndpointSliceUnsupportedAddressTypeIsNotResolved() {
        V1EndpointSlice slice = buildEndpointSlice("test-service-abc", SERVICE_NAME, "http", 8080,
                List.of("backend.example.com"), Boolean.TRUE, "FQDN");
        HttpRouteParser parser = sliceParser(List.of(slice), NAMESPACE, mockEndpointsLister(),
                serviceListerWithTargetPort("http", 80, "http"));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertFalse(config.isAllBackendsResolved());
        Assertions.assertEquals("BackendNotFound", config.getUnresolvedReason());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertTrue(upstreams.stream().noneMatch(upstream -> upstream.getUpstreamUrl().startsWith("backend.example.com")
                || upstream.getUpstreamUrl().startsWith("10.0.0.1:")));
    }

    /** IPv6 addresses from the legacy Endpoints fallback are bracketed too. */
    @Test
    public void testLegacyEndpointsIPv6AddressIsBracketed() {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints endpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("2001:db8::5"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);
        HttpRouteParser parser = new HttpRouteParser(new Lister<>(endpointsIndexer), mockEndpointSliceLister(),
                mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        List<DivideUpstream> upstreams = GsonUtils.getInstance()
                .fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class);
        Assertions.assertEquals(List.of("[2001:db8::5]:80"),
                upstreams.stream().map(DivideUpstream::getUpstreamUrl).toList());
    }

    private HttpRouteParser sliceParser(final List<V1EndpointSlice> slices, final String namespace,
                                        final Lister<V1Endpoints> endpointsLister, final Lister<V1Service> serviceLister) {
        Indexer<V1EndpointSlice> sliceIndexer = mock(Indexer.class);
        when(sliceIndexer.byIndex("namespace", namespace)).thenReturn(slices);
        return new HttpRouteParser(endpointsLister, new Lister<>(sliceIndexer), serviceLister, mockReferenceGrantLister());
    }

    private List<String> resolvedUpstreamUrls(final HttpRouteParser parser) {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route", NAMESPACE, "shenyu-gateway",
                SERVICE_NAME, 80, "/api", "PathPrefix", null, null);
        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());
        Assertions.assertTrue(config.isAllBackendsResolved(), String.valueOf(config.getUnresolvedReason()));
        return GsonUtils.getInstance().fromList(extractSelectors(config).get(0).getHandle(), DivideUpstream.class)
                .stream().map(DivideUpstream::getUpstreamUrl).toList();
    }

    private Lister<V1Service> serviceListerWithTargetPort(final String portName, final int servicePort, final String targetPortName) {
        return serviceListerWithPorts(new V1ServicePortBuilder().withName(portName).withPort(servicePort)
                .withNewTargetPort(targetPortName).build());
    }

    private Lister<V1Service> serviceListerWithPorts(final V1ServicePort... ports) {
        Indexer<V1Service> serviceIndexer = mock(Indexer.class);
        V1Service service = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec().addToPorts(ports).endSpec()
                .build();
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(service);
        return new Lister<>(serviceIndexer);
    }

    private V1EndpointSlice buildEndpointSlice(final String name, final String serviceLabel, final String portName,
                                               final int port, final List<String> addresses, final Boolean ready) {
        return buildEndpointSlice(name, serviceLabel, portName, port, addresses, ready, "IPv4");
    }

    private V1EndpointSlice buildEndpointSlice(final String name, final String serviceLabel, final String portName,
                                               final int port, final List<String> addresses, final Boolean ready,
                                               final String addressType) {
        V1Endpoint endpoint = new V1Endpoint().addresses(addresses);
        if (Objects.nonNull(ready)) {
            endpoint.setConditions(new V1EndpointConditions().ready(ready));
        }
        return buildEndpointSlice(name, serviceLabel, portName, port, addressType, List.of(endpoint));
    }

    private V1EndpointSlice buildEndpointSlice(final String name, final String serviceLabel, final String portName,
                                               final int port, final String addressType, final List<V1Endpoint> endpoints) {
        V1ObjectMeta metadata = new V1ObjectMeta();
        metadata.setNamespace(NAMESPACE);
        metadata.setName(name);
        metadata.setLabels(Map.of("kubernetes.io/service-name", serviceLabel));
        DiscoveryV1EndpointPort endpointPort = new DiscoveryV1EndpointPort();
        endpointPort.setName(portName);
        endpointPort.setPort(port);
        endpointPort.setProtocol("TCP");
        V1EndpointSlice slice = new V1EndpointSlice();
        slice.setMetadata(metadata);
        slice.setAddressType(addressType);
        slice.setPorts(List.of(endpointPort));
        slice.setEndpoints(endpoints);
        return slice;
    }

    private Lister<V1Endpoints> mockEndpointsLister() {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints mockedEndpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"), new V1EndpointAddress().ip("10.0.0.2"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(mockedEndpoints);
        return new Lister<>(endpointsIndexer);
    }

    /** Empty EndpointSlice lister: these cases exercise the legacy Endpoints fallback. */
    private Lister<V1EndpointSlice> mockEndpointSliceLister() {
        return new Lister<>(mock(Indexer.class));
    }

    /** Empty Service lister: the parser falls back to the Endpoints-only port heuristic, which is what the pre-existing parser tests exercise. */
    private Lister<V1Service> mockServiceLister() {
        return new Lister<>(mock(Indexer.class));
    }

    /** Empty ReferenceGrant lister: same-namespace backendRefs never consult grants, so all existing parser tests are unaffected by grant matching. */
    private Lister<DynamicKubernetesObject> mockReferenceGrantLister() {
        return new Lister<>(mock(Indexer.class));
    }

    /** Cross-namespace backendRef WITH a matching ReferenceGrant (to Service in the core group) resolves normally. */
    @Test
    public void testCrossNamespaceBackendRefWithGrantResolves() {
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withNewMetadata().withNamespace("other-ns").withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.1")).build())
                .build();
        when(endpointsIndexer.getByKey("other-ns/" + SERVICE_NAME)).thenReturn(endpoints);
        Lister<V1Endpoints> endpointsLister = new Lister<>(endpointsIndexer);

        Indexer<DynamicKubernetesObject> grantIndexer = mock(Indexer.class);
        when(grantIndexer.byIndex("namespace", "other-ns")).thenReturn(List.of(buildServiceGrant("other-ns", NAMESPACE, null)));
        HttpRouteParser parser = new HttpRouteParser(endpointsLister, mockEndpointSliceLister(), mockServiceLister(), new Lister<>(grantIndexer));

        DynamicKubernetesObject httpRoute = buildHTTPRoute(NAMESPACE, "test-route",
                NAMESPACE, "shenyu-gateway", SERVICE_NAME, SERVICE_PORT,
                "/api/**", "PathPrefix", null, null);
        JsonObject backendRef = httpRoute.getRaw().getAsJsonObject("spec")
                .getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("backendRefs").get(0).getAsJsonObject();
        backendRef.addProperty("namespace", "other-ns");

        ShenyuMemoryConfig config = parser.parse(httpRoute, List.of());

        Assertions.assertTrue(config.isAllBackendsResolved());
        Assertions.assertEquals(1, extractSelectors(config).size());
    }

    /**
     * Build a ReferenceGrant allowing an HTTPRoute from {@code fromNamespace} to
     * reference a Service (core group, group="") in {@code namespace}, optionally
     * restricted to {@code toName}.
     */
    private DynamicKubernetesObject buildServiceGrant(final String namespace, final String fromNamespace,
                                                      final String toName) {
        JsonObject metadata = new JsonObject();
        metadata.addProperty("namespace", namespace);
        metadata.addProperty("name", "allow-services");

        JsonObject from = new JsonObject();
        from.addProperty("group", "gateway.networking.k8s.io");
        from.addProperty("kind", "HTTPRoute");
        from.addProperty("namespace", fromNamespace);
        JsonArray fromArray = new JsonArray();
        fromArray.add(from);

        JsonObject to = new JsonObject();
        to.addProperty("group", "");
        to.addProperty("kind", "Service");
        if (Objects.nonNull(toName)) {
            to.addProperty("name", toName);
        }
        JsonArray toArray = new JsonArray();
        toArray.add(to);

        JsonObject spec = new JsonObject();
        spec.add("from", fromArray);
        spec.add("to", toArray);

        JsonObject raw = new JsonObject();
        raw.addProperty("apiVersion", "gateway.networking.k8s.io/v1beta1");
        raw.addProperty("kind", "ReferenceGrant");
        raw.add("metadata", metadata);
        raw.add("spec", spec);
        return new DynamicKubernetesObject(raw);
    }

    /** Route fields the controller cannot honour are rejected with a clear status message instead of being silently ignored. */
    @Test
    public void testUnsupportedRouteFieldsAreRejected() {
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject retry = buildHTTPRoute(NAMESPACE, "retry", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        retry.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .add("retry", JsonParser.parseString("{\"attempts\":2}"));
        ShenyuMemoryConfig retryConfig = parser.parse(retry, List.of());
        Assertions.assertTrue(retryConfig.getRouteConfigList().isEmpty());
        Assertions.assertEquals("rule 0: retry is not supported by ShenYu", retryConfig.getRuleRejectionMessage());

        DynamicKubernetesObject session = buildHTTPRoute(NAMESPACE, "session", NAMESPACE, "gateway", SERVICE_NAME, SERVICE_PORT,
                "/test", "Exact", null, null);
        session.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .add("sessionPersistence", JsonParser.parseString("{\"type\":\"Cookie\"}"));
        ShenyuMemoryConfig sessionConfig = parser.parse(session, List.of());
        Assertions.assertTrue(sessionConfig.getRouteConfigList().isEmpty());
        Assertions.assertEquals("rule 0: sessionPersistence is not supported by ShenYu", sessionConfig.getRuleRejectionMessage());

        DynamicKubernetesObject backendFilters = buildHTTPRoute(NAMESPACE, "backend-filters", NAMESPACE, "gateway",
                SERVICE_NAME, SERVICE_PORT, "/test", "Exact", null, null);
        JsonObject backendRef = backendFilters.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0)
                .getAsJsonObject().getAsJsonArray("backendRefs").get(0).getAsJsonObject();
        backendRef.add("filters", JsonParser.parseString("[{\"type\":\"BackendRequestHeaderModifier\"}]"));
        ShenyuMemoryConfig backendFilterConfig = parser.parse(backendFilters, List.of());
        Assertions.assertTrue(backendFilterConfig.getRouteConfigList().isEmpty());
        Assertions.assertEquals("rule 0: backendRefs[].filters is not supported by ShenYu", backendFilterConfig.getRuleRejectionMessage());

        backendRef.add("filters", new JsonArray());
        ShenyuMemoryConfig emptyFiltersConfig = parser.parse(backendFilters, List.of());
        Assertions.assertNull(emptyFiltersConfig.getRuleRejectionMessage());
        Assertions.assertFalse(emptyFiltersConfig.getRouteConfigList().isEmpty());
    }

    /** RegularExpression values are compiled with RE2 at parse time so unsupported PCRE syntax rejects the route. */
    @Test
    public void testRegularExpressionValuesAreValidatedWithRe2() {
        HttpRouteParser parser = new HttpRouteParser(mockEndpointsLister(), mockEndpointSliceLister(), mockServiceLister(), mockReferenceGrantLister());

        DynamicKubernetesObject invalidPath = buildHTTPRoute(NAMESPACE, "invalid-regex", NAMESPACE, "gateway",
                SERVICE_NAME, SERVICE_PORT, "(?=orders)", "RegularExpression", null, null);
        ShenyuMemoryConfig invalidPathConfig = parser.parse(invalidPath, List.of());
        Assertions.assertTrue(invalidPathConfig.getRouteConfigList().isEmpty());
        Assertions.assertTrue(invalidPathConfig.getRuleRejectionMessage()
                .startsWith("rule 0: matches[0].path has an invalid RegularExpression"));

        DynamicKubernetesObject validPath = buildHTTPRoute(NAMESPACE, "valid-regex", NAMESPACE, "gateway",
                SERVICE_NAME, SERVICE_PORT, "^/orders/[0-9]+$", "RegularExpression", null, null);
        ShenyuMemoryConfig validPathConfig = parser.parse(validPath, List.of());
        Assertions.assertNull(validPathConfig.getRuleRejectionMessage());
        Assertions.assertEquals(OperatorEnum.REGEX.getAlias(), firstRealCondition(
                extractSelectors(validPathConfig).get(0).getConditionList()).getOperator());

        DynamicKubernetesObject invalidHeader = buildHTTPRoute(NAMESPACE, "invalid-header-regex", NAMESPACE, "gateway",
                SERVICE_NAME, SERVICE_PORT, "/orders", "Exact", "X-Trace", "(?=abc)");
        invalidHeader.getRaw().getAsJsonObject("spec").getAsJsonArray("rules").get(0).getAsJsonObject()
                .getAsJsonArray("matches").get(0).getAsJsonObject().getAsJsonArray("headers").get(0)
                .getAsJsonObject().addProperty("type", "RegularExpression");
        Assertions.assertTrue(parser.parse(invalidHeader, List.of()).getRuleRejectionMessage()
                .startsWith("rule 0: matches[0].headers has an invalid RegularExpression"));

        DynamicKubernetesObject invalidQuery = buildHTTPRouteWithQueryParams(NAMESPACE, "invalid-query-regex", NAMESPACE,
                "gateway", SERVICE_NAME, SERVICE_PORT, "/orders", "Exact", "q", "(?=abc)", "RegularExpression");
        Assertions.assertTrue(parser.parse(invalidQuery, List.of()).getRuleRejectionMessage()
                .startsWith("rule 0: matches[0].queryParams has an invalid RegularExpression"));

        DynamicKubernetesObject validQuery = buildHTTPRouteWithQueryParams(NAMESPACE, "valid-query-regex", NAMESPACE,
                "gateway", SERVICE_NAME, SERVICE_PORT, "/orders", "Exact", "q", "a[0-9]+", "RegularExpression");
        Assertions.assertNull(parser.parse(validQuery, List.of()).getRuleRejectionMessage());
    }

    private List<SelectorData> extractSelectors(final ShenyuMemoryConfig config) {
        return config.getRouteConfigList().stream().map(r -> r.getSelectorData()).toList();
    }

    /** Padding conditions appended to reach the fixed selector condition count. */
    private boolean isPadding(final ConditionData condition) {
        return ParamTypeEnum.URI.getName().equals(condition.getParamType())
                && OperatorEnum.STARTS_WITH.getAlias().equals(condition.getOperator())
                && "/".equals(condition.getParamValue());
    }

    /** Real (non-padding) conditions come first; padding is only appended at the end. */
    private ConditionData firstRealCondition(final List<ConditionData> conditions) {
        return conditions.stream().filter(c -> !isPadding(c)).findFirst().orElseThrow();
    }

    private List<RuleData> extractRules(final ShenyuMemoryConfig config) {
        return config.getRouteConfigList().stream().flatMap(r -> r.getRuleDataList().stream()).toList();
    }

    private DynamicKubernetesObject buildHTTPRoute(final String routeNamespace, final String routeName,
                                                    final String gatewayNamespace, final String gatewayName,
                                                    final String serviceName, final int port,
                                                    final String pathValue, final String pathType,
                                                    final String headerName, final String headerValue) {
        JsonObject metadata = new JsonObject();
        metadata.addProperty("namespace", routeNamespace);
        metadata.addProperty("name", routeName);

        JsonObject parentRef = new JsonObject();
        parentRef.addProperty("name", gatewayName);
        parentRef.addProperty("namespace", gatewayNamespace);
        JsonArray parentRefs = new JsonArray();
        parentRefs.add(parentRef);

        JsonObject backendRef = new JsonObject();
        backendRef.addProperty("name", serviceName);
        backendRef.addProperty("port", port);
        JsonArray backendRefs = new JsonArray();
        backendRefs.add(backendRef);

        JsonObject pathMatch = new JsonObject();
        pathMatch.addProperty("type", pathType);
        pathMatch.addProperty("value", pathValue);
        JsonObject match = new JsonObject();
        match.add("path", pathMatch);

        if (Objects.nonNull(headerName) && Objects.nonNull(headerValue)) {
            JsonObject header = new JsonObject();
            header.addProperty("name", headerName);
            header.addProperty("value", headerValue);
            header.addProperty("type", "Exact");
            JsonArray headers = new JsonArray();
            headers.add(header);
            match.add("headers", headers);
        }

        JsonArray matches = new JsonArray();
        matches.add(match);

        JsonObject rule = new JsonObject();
        rule.add("backendRefs", backendRefs);
        rule.add("matches", matches);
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

    private DynamicKubernetesObject buildHTTPRouteWithHostnames(final String routeNamespace, final String routeName,
                                                                 final String gatewayNamespace, final String gatewayName,
                                                                 final String serviceName, final int port,
                                                                 final String pathValue, final String pathType,
                                                                 final String[] hostnames) {
        DynamicKubernetesObject httpRoute = buildHTTPRoute(routeNamespace, routeName,
                gatewayNamespace, gatewayName, serviceName, port, pathValue, pathType, null, null);

        JsonArray hostnameArray = new JsonArray();
        for (String hostname : hostnames) {
            hostnameArray.add(hostname);
        }
        httpRoute.getRaw().getAsJsonObject("spec").add("hostnames", hostnameArray);
        return httpRoute;
    }

    private DynamicKubernetesObject buildHTTPRouteWithQueryParams(final String routeNamespace, final String routeName,
                                                                   final String gatewayNamespace, final String gatewayName,
                                                                   final String serviceName, final int port,
                                                                   final String pathValue, final String pathType,
                                                                   final String queryName, final String queryValue,
                                                                   final String queryType) {
        JsonObject queryParam = new JsonObject();
        queryParam.addProperty("name", queryName);
        queryParam.addProperty("value", queryValue);
        queryParam.addProperty("type", queryType);
        JsonArray queryParams = new JsonArray();
        queryParams.add(queryParam);

        final DynamicKubernetesObject httpRoute = buildHTTPRoute(routeNamespace, routeName,
                gatewayNamespace, gatewayName, serviceName, port, pathValue, pathType, null, null);
        JsonArray rules = httpRoute.getRaw().getAsJsonObject("spec").getAsJsonArray("rules");
        JsonObject firstRule = rules.get(0).getAsJsonObject();
        JsonObject firstMatch = firstRule.getAsJsonArray("matches").get(0).getAsJsonObject();
        firstMatch.add("queryParams", queryParams);

        return httpRoute;
    }

}
