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

package org.apache.shenyu.k8s.parser;

import com.google.common.math.LongMath;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.re2j.PatternSyntaxException;
import io.kubernetes.client.custom.IntOrString;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.DiscoveryV1EndpointPort;
import io.kubernetes.client.openapi.models.V1Endpoint;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointConditions;
import io.kubernetes.client.openapi.models.V1EndpointSlice;
import io.kubernetes.client.openapi.models.V1EndpointSubset;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServicePort;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.common.dto.convert.rule.RequestHandle;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.GatewayApiConstants;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.JsonFields;
import org.apache.shenyu.k8s.common.ReferenceGrants;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Parses an HTTPRoute into ShenYu divide selectors/rules; pure, no cache or data-plane
 * side effects. Match precedence follows the spec (hostname, path, method presence, header
 * count, query count, first rule) and is encoded in the selector sort; because the data
 * plane prefers the matching selector with the most conditions before comparing sort
 * ({@code AbstractShenyuPlugin#matchSelector}), every selector's condition list is
 * padded to a fixed length above the CRD maximum with always-true duplicates so the sort
 * alone decides. {@code HTTPRouteReconciler} replaces this per-route precedence sort with
 * a dense cluster-wide rank that applies the cross-Route tie-break (oldest creation
 * timestamp, then namespace/name). The traffic share of invalid weighted backendRefs goes
 * to a loopback fail-target upstream: the connection is refused instantly, so the request
 * fails with a 500 instead of re-flowing onto healthy backends.
 */
public class HttpRouteParser {

    private static final Logger LOG = LoggerFactory.getLogger(HttpRouteParser.class);

    private static final Pattern DURATION = Pattern.compile("(?:[0-9]{1,5}(?:ms|h|m|s)){1,4}");

    private static final Pattern COMPONENT = Pattern.compile("([0-9]{1,5})(ms|h|m|s)");

    private static final String ID_PREFIX = "gwapi-";

    private static final String NO_HOSTNAME_PLACEHOLDER = "_";

    private static final String REGULAR_EXPRESSION = "RegularExpression";

    private static final String RULE_RETRY = "retry";

    private static final String RULE_SESSION_PERSISTENCE = "sessionPersistence";

    private static final String FIELD_TYPE = "type";

    private static final String FIELD_NAME = "name";

    private static final String FIELD_VALUE = "value";

    private static final String FIELD_PORT = "port";

    private static final String FIELD_STATUS_CODE = "statusCode";

    private static final String FIELD_PATH = "path";

    private static final String FIELD_MATCHES = "matches";

    private static final String FIELD_HEADERS = "headers";

    private static final String FIELD_QUERY_PARAMS = "queryParams";

    private static final String NAME_SEPARATOR = "-";

    private static final String SLASH = "/";

    /**
     * Packed precedence rank (hostname 8b, path 11b, method 1b, headers 4b, query 4b,
     * rule 4b); toggled sign bit so signed int order equals unsigned rank order, lower wins.
     */
    private static final int SORT_SIGN_BIT = Integer.MIN_VALUE;

    /** Condition-list length selectors are padded to, above the CRD maximum of 35 (hostname + 34 match conditions). */
    private static final int CONDITION_COUNT_FLOOR = 36;

    private static final int HOSTNAME_RANK_SHIFT = 24;

    private static final int PATH_RANK_SHIFT = 13;

    private static final int METHOD_RANK_SHIFT = 12;

    private static final int HEADER_RANK_SHIFT = 8;

    private static final int QUERY_RANK_SHIFT = 4;

    private static final int HOSTNAME_NONE_RANK = 255;

    private static final int HOSTNAME_EXACT_RANK = 0;

    /** Wildcard rank: 253 - suffix length, so longer suffixes outrank shorter ones. */
    private static final int HOSTNAME_WILDCARD_BASE = 253;

    private static final int PATH_EXACT_RANK = 0;

    private static final int PATH_PREFIX_BASE = 1026;

    private static final int PATH_REGEX_RANK = 1026;

    private static final int PATH_NONE_RANK = 1027;

    private static final int PATH_MAX_LENGTH = 1024;

    private static final int METHOD_PRESENT_RANK = 0;

    private static final int METHOD_ABSENT_RANK = 1;

    private static final int MATCH_COUNT_RANK_BASE = 15;

    private static final int RULE_RANK_MAX = 15;

    /** Loopback port 1 has no listener in the pod: connections are refused instantly, failing the invalid share with a 500. */
    private static final String FAIL_TARGET_URL = "127.0.0.1:1";

    private static final String FILTER_REQUEST_HEADER_MODIFIER = "RequestHeaderModifier";

    private static final String FILTER_REQUEST_REDIRECT = "RequestRedirect";

    private static final String REDIRECT_SCHEME_HTTP = "http";

    private static final String REDIRECT_SCHEME_HTTPS = "https";

    private static final String REDIRECT_PATH_FULL = "ReplaceFullPath";

    private static final String REDIRECT_PATH_PREFIX = "ReplacePrefixMatch";

    private static final String PATH_TYPE_EXACT = "Exact";

    private static final String PATH_TYPE_PREFIX = "PathPrefix";

    private static final int DEFAULT_REDIRECT_STATUS = 302;

    private static final int HTTP_PORT = 80;

    private static final int HTTPS_PORT = 443;

    private static final int MIN_PORT = 1;

    private static final int MAX_PORT = 65535;

    private static final Set<Integer> REDIRECT_STATUS_CODES = Set.of(301, 302, 303, 307, 308);

    private static final String ADDRESS_TYPE_IPV4 = "IPv4";

    private static final String ADDRESS_TYPE_IPV6 = "IPv6";

    private final Lister<V1Endpoints> endpointsLister;

    private final Lister<V1EndpointSlice> endpointSliceLister;

    private final Lister<V1Service> serviceLister;

    private final Lister<DynamicKubernetesObject> referenceGrantLister;

    public HttpRouteParser(final Lister<V1Endpoints> endpointsLister,
                           final Lister<V1EndpointSlice> endpointSliceLister,
                           final Lister<V1Service> serviceLister,
                           final Lister<DynamicKubernetesObject> referenceGrantLister) {
        this.endpointsLister = endpointsLister;
        this.endpointSliceLister = endpointSliceLister;
        this.serviceLister = serviceLister;
        this.referenceGrantLister = referenceGrantLister;
    }

    /**
     * Parse the HTTPRoute into a ShenYu config snapshot.
     * @param httpRoute the route object
     * @param hostnames effective hostnames (route × listener intersection); empty means "any host"
     * @return the parsed config, never null
     */
    public ShenyuMemoryConfig parse(final DynamicKubernetesObject httpRoute, final List<String> hostnames) {
        ShenyuMemoryConfig res = new ShenyuMemoryConfig();
        String namespace = Objects.requireNonNull(httpRoute.getMetadata()).getNamespace();
        String routeName = httpRoute.getMetadata().getName();
        List<IngressConfiguration> routeConfigList = new ArrayList<>();
        res.setRouteConfigList(routeConfigList);

        JsonObject spec = JsonFields.getJsonObject(httpRoute.getRaw(), "spec");
        if (Objects.nonNull(spec)) {
            JsonArray rules = JsonFields.getJsonArray(spec, "rules");
            ResolveState resolveState = new ResolveState();
            for (int ruleIndex = 0; Objects.nonNull(rules) && ruleIndex < rules.size(); ruleIndex++) {
                if (rules.get(ruleIndex).isJsonObject()) {
                    processRule(rules.get(ruleIndex).getAsJsonObject(), hostnames, namespace, routeName, ruleIndex,
                            routeConfigList, resolveState);
                }
            }
            res.setAllBackendsResolved(!resolveState.anyUnresolved);
            res.setUnresolvedReason(resolveState.reason);
            res.setRuleRejectionMessage(resolveState.rejectionMessage);
            res.setHasUnsupportedFilters(resolveState.unsupportedFilters);
        }
        return res;
    }

    private void processRule(final JsonObject rule, final List<String> hostnames, final String namespace,
                             final String routeName, final int ruleIndex,
                             final List<IngressConfiguration> routeConfigList,
                             final ResolveState resolveState) {
        JsonArray filtersArray = JsonFields.getJsonArray(rule, "filters");
        RuleFilters filters;
        try {
            filters = parseFilters(filtersArray);
        } catch (IllegalArgumentException ex) {
            // Unsupported filters must surface as Accepted=False/UnsupportedValue, never apply partially.
            if (Objects.nonNull(filtersArray) && !filtersArray.isEmpty()) {
                resolveState.unsupportedFilters = true;
            }
            resolveState.reject(ruleIndex, ex.getMessage());
            LOG.warn("HTTPRoute {}/{} rule {} has unsupported filters: {}", namespace, routeName, ruleIndex, ex.getMessage());
            return;
        }
        RouteContext route = new RouteContext(namespace, routeName, ruleIndex, routeConfigList);
        String ignoredField = ignoredRuleField(rule);
        if (Objects.nonNull(ignoredField)) {
            resolveState.reject(ruleIndex, ignoredField + " is not supported by ShenYu");
            return;
        }
        try {
            validateRegularExpressions(rule);
        } catch (IllegalArgumentException ex) {
            resolveState.reject(ruleIndex, ex.getMessage());
            return;
        }
        if (Objects.nonNull(filters.redirect)) {
            processRedirectRule(rule, filters.redirect, hostnames, route, resolveState);
            return;
        }

        DivideRuleHandle handle;
        try {
            handle = parseDivideRuleHandle(rule);
        } catch (IllegalArgumentException ex) {
            resolveState.reject(ruleIndex, ex.getMessage());
            return;
        }

        // Without backendRefs there is no ShenYu equivalent; leave requests unmatched.
        JsonArray backendRefs = JsonFields.getJsonArray(rule, "backendRefs");
        if (Objects.isNull(backendRefs) || backendRefs.isEmpty()) {
            return;
        }

        BackendResolveResult result = parseBackendRefs(backendRefs, namespace, routeName);
        if (result.unresolvedCount > 0) {
            resolveState.anyUnresolved = true;
            if (Objects.isNull(resolveState.reason)) {
                resolveState.reason = result.unresolvedReason;
            }
            LOG.warn("HTTPRoute {}/{} rule {} has {} unresolved backendRef(s)",
                    namespace, routeName, ruleIndex, result.unresolvedCount);
        }

        // All backends valid with weight 0: removed from rotation, nothing to program.
        if (result.upstreams.isEmpty()) {
            return;
        }
        emitRuleSelectors(rule, hostnames, namespace, routeName, ruleIndex, routeConfigList, result.upstreams, handle);
        if (Objects.nonNull(filters.headerModifier) && !filters.headerModifier.isEmpty()) {
            emitRequestHeaderSelectors(rule, filters.headerModifier, hostnames, route);
        }
    }

    private RuleFilters parseFilters(final JsonArray filters) {
        RuleFilters result = new RuleFilters();
        if (Objects.isNull(filters) || filters.isEmpty()) {
            return result;
        }
        boolean headerModifierSeen = false;
        boolean redirectSeen = false;
        for (JsonElement element : filters) {
            if (!element.isJsonObject()) {
                throw new IllegalArgumentException("filters must contain objects");
            }
            JsonObject filter = element.getAsJsonObject();
            String type = JsonFields.getString(filter, FIELD_TYPE);
            if (FILTER_REQUEST_HEADER_MODIFIER.equals(type)) {
                if (headerModifierSeen) {
                    throw new IllegalArgumentException("duplicate RequestHeaderModifier filter");
                }
                headerModifierSeen = true;
                result.headerModifier = parseHeaderModifier(filter);
            } else if (FILTER_REQUEST_REDIRECT.equals(type)) {
                if (redirectSeen) {
                    throw new IllegalArgumentException("duplicate RequestRedirect filter");
                }
                redirectSeen = true;
                result.redirect = parseRedirect(filter);
            } else if (Objects.isNull(type)) {
                throw new IllegalArgumentException("filters are not supported by ShenYu");
            } else {
                throw new IllegalArgumentException("filter " + type + " is not supported by ShenYu");
            }
        }
        return result;
    }

    private HeaderModifier parseHeaderModifier(final JsonObject filter) {
        JsonObject modifier = JsonFields.getJsonObject(filter, "requestHeaderModifier");
        if (Objects.isNull(modifier)) {
            throw new IllegalArgumentException("requestHeaderModifier must be an object");
        }
        HeaderModifier result = new HeaderModifier();
        readHeaderList(modifier, "set", result.setHeaders);
        readHeaderList(modifier, "add", result.addHeaders);
        JsonArray remove = requireArrayIfPresent(modifier, "remove");
        if (Objects.nonNull(remove)) {
            for (JsonElement element : remove) {
                if (!element.isJsonPrimitive() || !element.getAsJsonPrimitive().isString() || element.getAsString().isEmpty()) {
                    throw new IllegalArgumentException("requestHeaderModifier.remove must contain header names");
                }
                result.removeHeaders.add(element.getAsString());
            }
        }
        return result;
    }

    private void readHeaderList(final JsonObject modifier, final String field, final Map<String, String> target) {
        JsonArray array = requireArrayIfPresent(modifier, field);
        if (Objects.isNull(array)) {
            return;
        }
        for (JsonElement element : array) {
            if (!element.isJsonObject()) {
                throw new IllegalArgumentException("requestHeaderModifier." + field + " entries must be objects");
            }
            JsonObject header = element.getAsJsonObject();
            String name = JsonFields.getString(header, FIELD_NAME);
            String value = JsonFields.getString(header, FIELD_VALUE);
            if (Objects.isNull(name) || name.isEmpty() || Objects.isNull(value)) {
                throw new IllegalArgumentException("requestHeaderModifier." + field + " entries require name and value");
            }
            target.put(name, value);
        }
    }

    private JsonArray requireArrayIfPresent(final JsonObject object, final String field) {
        if (!object.has(field) || object.get(field).isJsonNull()) {
            return null;
        }
        JsonArray array = JsonFields.getJsonArray(object, field);
        if (Objects.isNull(array)) {
            throw new IllegalArgumentException(field + " must be an array");
        }
        return array;
    }

    private RedirectSpec parseRedirect(final JsonObject filter) {
        JsonObject redirect = JsonFields.getJsonObject(filter, "requestRedirect");
        if (Objects.isNull(redirect)) {
            throw new IllegalArgumentException("requestRedirect must be an object");
        }
        RedirectSpec spec = new RedirectSpec();
        String scheme = JsonFields.getString(redirect, "scheme");
        if (Objects.nonNull(scheme) && !REDIRECT_SCHEME_HTTP.equals(scheme) && !REDIRECT_SCHEME_HTTPS.equals(scheme)) {
            throw new IllegalArgumentException("requestRedirect.scheme must be http or https");
        }
        spec.scheme = scheme;
        String hostname = JsonFields.getString(redirect, "hostname");
        if (Objects.isNull(hostname) || hostname.isEmpty()) {
            throw new IllegalArgumentException("requestRedirect.hostname is required by ShenYu");
        }
        spec.hostname = hostname;
        parseRedirectPort(redirect, spec);
        parseRedirectStatus(redirect, spec);
        parseRedirectPath(redirect, spec);
        return spec;
    }

    private void parseRedirectPort(final JsonObject redirect, final RedirectSpec spec) {
        if (!redirect.has(FIELD_PORT) || redirect.get(FIELD_PORT).isJsonNull()) {
            return;
        }
        Long port = JsonFields.getLong(redirect, FIELD_PORT);
        if (Objects.isNull(port) || port < MIN_PORT || port > MAX_PORT) {
            throw new IllegalArgumentException("requestRedirect.port must be between 1 and 65535");
        }
        spec.port = port.intValue();
    }

    private void parseRedirectStatus(final JsonObject redirect, final RedirectSpec spec) {
        if (!redirect.has(FIELD_STATUS_CODE) || redirect.get(FIELD_STATUS_CODE).isJsonNull()) {
            return;
        }
        Long status = JsonFields.getLong(redirect, FIELD_STATUS_CODE);
        if (Objects.isNull(status) || !REDIRECT_STATUS_CODES.contains(status.intValue())) {
            throw new IllegalArgumentException("requestRedirect.statusCode must be 301, 302, 303, 307 or 308");
        }
        spec.statusCode = status.intValue();
    }

    private void parseRedirectPath(final JsonObject redirect, final RedirectSpec spec) {
        if (!redirect.has(FIELD_PATH) || redirect.get(FIELD_PATH).isJsonNull()) {
            return;
        }
        JsonObject path = JsonFields.getJsonObject(redirect, FIELD_PATH);
        if (Objects.isNull(path)) {
            throw new IllegalArgumentException("requestRedirect.path must be an object");
        }
        String type = JsonFields.getString(path, FIELD_TYPE);
        if (REDIRECT_PATH_FULL.equals(type)) {
            String replaceFullPath = JsonFields.getString(path, "replaceFullPath");
            if (Objects.isNull(replaceFullPath)) {
                throw new IllegalArgumentException("requestRedirect.path.replaceFullPath is required");
            }
            spec.pathType = REDIRECT_PATH_FULL;
            spec.pathValue = replaceFullPath;
        } else if (REDIRECT_PATH_PREFIX.equals(type)) {
            String replacePrefixMatch = JsonFields.getString(path, "replacePrefixMatch");
            if (Objects.isNull(replacePrefixMatch)) {
                throw new IllegalArgumentException("requestRedirect.path.replacePrefixMatch is required");
            }
            spec.pathType = REDIRECT_PATH_PREFIX;
            spec.pathValue = replacePrefixMatch;
        } else {
            throw new IllegalArgumentException("requestRedirect.path.type must be ReplaceFullPath or ReplacePrefixMatch");
        }
    }

    private void processRedirectRule(final JsonObject rule, final RedirectSpec redirect, final List<String> hostnames,
                                     final RouteContext route, final ResolveState resolveState) {
        JsonArray backendRefs = JsonFields.getJsonArray(rule, "backendRefs");
        if (Objects.nonNull(backendRefs) && !backendRefs.isEmpty()) {
            resolveState.reject(route.ruleIndex, "RequestRedirect filter must not be used together with backendRefs");
            return;
        }
        JsonArray matches = JsonFields.getJsonArray(rule, FIELD_MATCHES);
        if (REDIRECT_PATH_PREFIX.equals(redirect.pathType) && !hasSinglePrefixMatch(matches)) {
            resolveState.reject(route.ruleIndex, "ReplacePrefixMatch requires exactly one PathPrefix match");
            return;
        }
        try {
            validateRedirectMatches(matches, redirect);
            emitRedirectSelectors(redirect, matches, hostnames, route);
        } catch (IllegalArgumentException ex) {
            resolveState.reject(route.ruleIndex, ex.getMessage());
        }
    }

    private boolean hasSinglePrefixMatch(final JsonArray matches) {
        if (Objects.isNull(matches) || matches.size() != 1 || !matches.get(0).isJsonObject()) {
            return false;
        }
        JsonObject path = JsonFields.getJsonObject(matches.get(0).getAsJsonObject(), FIELD_PATH);
        if (Objects.isNull(path)) {
            return false;
        }
        String type = JsonFields.getString(path, FIELD_TYPE);
        return Objects.isNull(type) || PATH_TYPE_PREFIX.equals(type);
    }

    private void validateRedirectMatches(final JsonArray matches, final RedirectSpec redirect) {
        if (Objects.isNull(matches) || Objects.nonNull(redirect.pathType)) {
            return;
        }
        for (JsonElement element : matches) {
            if (!element.isJsonObject()) {
                continue;
            }
            JsonObject path = JsonFields.getJsonObject(element.getAsJsonObject(), FIELD_PATH);
            String pathType = JsonFields.getString(path, FIELD_TYPE);
            if (Objects.nonNull(pathType) && !PATH_TYPE_PREFIX.equals(pathType) && !PATH_TYPE_EXACT.equals(pathType)) {
                throw new IllegalArgumentException("RequestRedirect with " + pathType + " path match is not supported by ShenYu");
            }
        }
    }

    private void emitRedirectSelectors(final RedirectSpec redirect, final JsonArray matches,
                                       final List<String> hostnames, final RouteContext route) {
        if (Objects.nonNull(matches) && !matches.isEmpty()) {
            for (int matchIndex = 0; matchIndex < matches.size(); matchIndex++) {
                if (!matches.get(matchIndex).isJsonObject()) {
                    continue;
                }
                JsonObject match = matches.get(matchIndex).getAsJsonObject();
                List<ConditionData> matchConditions = new ArrayList<>();
                appendMatchConditions(matchConditions, match);
                String handleJson = buildRedirectHandleJson(redirect, match);
                emitPluginSelectors(PluginEnum.REDIRECT, route, hostnames,
                        new MatchEmission(match, matchIndex, matchConditions, handleJson));
            }
            return;
        }
        JsonObject noMatch = new JsonObject();
        emitPluginSelectors(PluginEnum.REDIRECT, route, hostnames,
                new MatchEmission(noMatch, 0, new ArrayList<>(), buildRedirectHandleJson(redirect, noMatch)));
    }

    private void emitRequestHeaderSelectors(final JsonObject rule, final HeaderModifier modifier,
                                            final List<String> hostnames, final RouteContext route) {
        String handleJson = GsonUtils.getInstance().toJson(buildRequestHandle(modifier));
        JsonArray matches = JsonFields.getJsonArray(rule, FIELD_MATCHES);
        if (Objects.nonNull(matches) && !matches.isEmpty()) {
            for (int matchIndex = 0; matchIndex < matches.size(); matchIndex++) {
                if (!matches.get(matchIndex).isJsonObject()) {
                    continue;
                }
                JsonObject match = matches.get(matchIndex).getAsJsonObject();
                List<ConditionData> matchConditions = new ArrayList<>();
                appendMatchConditions(matchConditions, match);
                emitPluginSelectors(PluginEnum.REQUEST, route, hostnames,
                        new MatchEmission(match, matchIndex, matchConditions, handleJson));
            }
            return;
        }
        JsonObject noMatch = new JsonObject();
        emitPluginSelectors(PluginEnum.REQUEST, route, hostnames,
                new MatchEmission(noMatch, 0, new ArrayList<>(), handleJson));
    }

    private void emitPluginSelectors(final PluginEnum plugin, final RouteContext route,
                                     final List<String> hostnames, final MatchEmission emission) {
        if (hostnames.isEmpty()) {
            int sort = selectorSort(null, emission.match, route.ruleIndex);
            addPluginSelectorRule(plugin, route, new SelectorTarget(null, emission.matchIndex, sort),
                    emission.matchConditions, emission.handleJson);
            return;
        }
        for (String hostname : hostnames) {
            int sort = selectorSort(hostname, emission.match, route.ruleIndex);
            addPluginSelectorRule(plugin, route, new SelectorTarget(hostname, emission.matchIndex, sort),
                    composeConditions(hostname, emission.matchConditions), emission.handleJson);
        }
    }

    private void addPluginSelectorRule(final PluginEnum plugin, final RouteContext route, final SelectorTarget target,
                                       final List<ConditionData> conditions, final String handleJson) {
        List<ConditionData> realConditions = new ArrayList<>(conditions);
        if (realConditions.isEmpty()) {
            realConditions.add(matchAllCondition());
        }
        String selectorId = deterministicPluginSelectorId(plugin, route, target);
        String hostComponent = Objects.isNull(target.hostname) ? "" : NAME_SEPARATOR + target.hostname;
        String selectorName = route.routeName + "-rule-" + route.ruleIndex + hostComponent + "-m" + target.matchIndex
                + NAME_SEPARATOR + plugin.getName();
        SelectorData selectorData = SelectorData.builder()
                .id(selectorId)
                .pluginId(String.valueOf(plugin.getCode()))
                .pluginName(plugin.getName())
                .name(selectorName)
                .sort(target.sort)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .enabled(true)
                .logged(false)
                .continued(true)
                .conditionList(padToConditionFloor(new ArrayList<>(realConditions)))
                .build();
        RuleData ruleData = buildPluginRuleData(plugin, selectorId, selectorName, realConditions, handleJson);
        route.routeConfigList.add(new IngressConfiguration(selectorData, List.of(ruleData), null));
    }

    private RequestHandle buildRequestHandle(final HeaderModifier modifier) {
        RequestHandle requestHandle = new RequestHandle();
        // Keep exchange headers untouched for divide selector/rule matching; the upstream HTTP client applies the change.
        requestHandle.setDeferHeaderModification(Boolean.TRUE);
        RequestHandle.ShenyuRequestHeader header = requestHandle.new ShenyuRequestHeader();
        header.setSetHeaders(new LinkedHashMap<>(modifier.setHeaders));
        header.setAddHeaders(new LinkedHashMap<>(modifier.addHeaders));
        header.setRemoveHeaderKeys(new LinkedHashSet<>(modifier.removeHeaders));
        requestHandle.setHeader(header);
        return requestHandle;
    }

    private String buildRedirectHandleJson(final RedirectSpec redirect, final JsonObject match) {
        RedirectHandle handle = new RedirectHandle();
        handle.setHttpStatusCode(redirect.statusCode);
        handle.setRedirectURI(buildRedirectUri(redirect, match));
        return GsonUtils.getInstance().toJson(handle);
    }

    private String buildRedirectUri(final RedirectSpec redirect, final JsonObject match) {
        String scheme = Objects.nonNull(redirect.scheme) ? redirect.scheme : REDIRECT_SCHEME_HTTP;
        StringBuilder uri = new StringBuilder(scheme).append("://").append(redirect.hostname);
        if (Objects.nonNull(redirect.port) && !isDefaultRedirectPort(scheme, redirect.port)) {
            uri.append(':').append(redirect.port);
        }
        return uri.append(redirectPath(redirect, match)).toString();
    }

    private boolean isDefaultRedirectPort(final String scheme, final int port) {
        return (REDIRECT_SCHEME_HTTP.equals(scheme) && port == HTTP_PORT)
                || (REDIRECT_SCHEME_HTTPS.equals(scheme) && port == HTTPS_PORT);
    }

    private String redirectPath(final RedirectSpec redirect, final JsonObject match) {
        if (Objects.nonNull(redirect.pathType)) {
            return normalizeRedirectPath(redirect.pathValue);
        }
        JsonObject path = JsonFields.getJsonObject(match, FIELD_PATH);
        String pathValue = JsonFields.getString(path, FIELD_VALUE);
        return normalizeRedirectPath(pathValue);
    }

    private String normalizeRedirectPath(final String path) {
        if (Objects.isNull(path) || path.isEmpty()) {
            return SLASH;
        }
        return path.startsWith(SLASH) ? path : SLASH + path;
    }

    private String deterministicPluginSelectorId(final PluginEnum plugin, final RouteContext route, final SelectorTarget target) {
        String hostComponent = Objects.isNull(target.hostname) ? NO_HOSTNAME_PLACEHOLDER : target.hostname;
        String key = route.namespace + SLASH + route.routeName + "/r" + route.ruleIndex
                + "/h" + hostComponent + "/m" + target.matchIndex + "/p" + plugin.getName();
        return ID_PREFIX + UUID.nameUUIDFromBytes(key.getBytes(StandardCharsets.UTF_8));
    }

    private RuleData buildPluginRuleData(final PluginEnum plugin, final String selectorId, final String selectorName,
                                         final List<ConditionData> conditions, final String handleJson) {
        return RuleData.builder()
                .id(selectorId + "/rule")
                .selectorId(selectorId)
                .name(selectorName)
                .pluginName(plugin.getName())
                .sort(1)
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(conditions)
                .handle(handleJson)
                .logged(false)
                .enabled(true)
                .build();
    }

    /**
     * Fan the rule out into selectors/rules: one selector per (hostname, match) pair, all
     * sharing the rule's upstream list.
     */
    private void emitRuleSelectors(final JsonObject rule, final List<String> hostnames, final String namespace,
                                   final String routeName, final int ruleIndex,
                                   final List<IngressConfiguration> routeConfigList,
                                   final List<DivideUpstream> upstreamList, final DivideRuleHandle handle) {
        // One selector per hostname: AND semantics cannot express "any of these hostnames".
        JsonArray matches = JsonFields.getJsonArray(rule, FIELD_MATCHES);
        if (Objects.nonNull(matches) && !matches.isEmpty()) {
            for (int matchIndex = 0; matchIndex < matches.size(); matchIndex++) {
                if (!matches.get(matchIndex).isJsonObject()) {
                    continue;
                }
                JsonObject match = matches.get(matchIndex).getAsJsonObject();
                List<ConditionData> matchConditions = new ArrayList<>();
                appendMatchConditions(matchConditions, match);
                if (hostnames.isEmpty()) {
                    addSelectorRule(routeConfigList, namespace, routeName, ruleIndex, null,
                            matchIndex, selectorSort(null, match, ruleIndex), matchConditions, upstreamList, handle);
                } else {
                    for (String hostname : hostnames) {
                        addSelectorRule(routeConfigList, namespace, routeName, ruleIndex,
                                hostname, matchIndex, selectorSort(hostname, match, ruleIndex),
                                composeConditions(hostname, matchConditions), upstreamList, handle);
                    }
                }
            }
        } else {
            // Spec: a rule without matches matches everything, like PathPrefix /
            JsonObject noMatch = new JsonObject();
            if (hostnames.isEmpty()) {
                addSelectorRule(routeConfigList, namespace, routeName, ruleIndex, null,
                        0, selectorSort(null, noMatch, ruleIndex), new ArrayList<>(), upstreamList, handle);
            } else {
                for (String hostname : hostnames) {
                    addSelectorRule(routeConfigList, namespace, routeName, ruleIndex,
                            hostname, 0, selectorSort(hostname, noMatch, ruleIndex),
                            composeConditions(hostname, new ArrayList<>()), upstreamList, handle);
                }
            }
        }
    }

    private void addSelectorRule(final List<IngressConfiguration> routeConfigList,
                                 final String namespace, final String routeName, final int ruleIndex,
                                 final String hostname, final int matchIndex, final int sort,
                                 final List<ConditionData> conditions, final List<DivideUpstream> upstreamList, final DivideRuleHandle handle) {
        // A CUSTOM_FLOW selector with no conditions never matches; match-all fills the gap.
        if (conditions.isEmpty()) {
            conditions.add(matchAllCondition());
        }
        String selectorId = deterministicSelectorId(namespace, routeName, ruleIndex, hostname, matchIndex);
        String ruleId = deterministicRuleId(selectorId, matchIndex);
        String hostComponent = Objects.isNull(hostname) ? "" : NAME_SEPARATOR + hostname;
        String selectorName = routeName + "-rule-" + ruleIndex + hostComponent + "-m" + matchIndex;
        // Only the selector is padded: rules compete only within their own selector, so padding them would add nothing.
        SelectorData selectorData = buildSelectorData(selectorId, selectorName, sort,
                padToConditionFloor(conditions), upstreamList);
        RuleData ruleData = buildRuleData(ruleId, selectorId, selectorName, conditions, handle);
        routeConfigList.add(new IngressConfiguration(selectorData, List.of(ruleData), null));
    }

    /** Pad to the fixed condition count so the precedence-encoded sort alone decides (see class javadoc). */
    private List<ConditionData> padToConditionFloor(final List<ConditionData> conditions) {
        if (conditions.size() >= CONDITION_COUNT_FLOOR) {
            return conditions;
        }
        List<ConditionData> padded = new ArrayList<>(conditions);
        while (padded.size() < CONDITION_COUNT_FLOOR) {
            padded.add(matchAllCondition());
        }
        return padded;
    }

    /** Every request path starts with '/', so this condition matches all requests. */
    private ConditionData matchAllCondition() {
        ConditionData condition = new ConditionData();
        condition.setParamType(ParamTypeEnum.URI.getName());
        condition.setOperator(OperatorEnum.STARTS_WITH.getAlias());
        condition.setParamValue(SLASH);
        return condition;
    }

    private List<ConditionData> composeConditions(final String hostname,
                                                  final List<ConditionData> matchConditions) {
        List<ConditionData> conditions = new ArrayList<>();
        conditions.add(buildHostnameCondition(hostname));
        conditions.addAll(matchConditions);
        return conditions;
    }

    /** Deterministic ID: a resync upserts instead of delete-then-create on the data plane. */
    private String deterministicSelectorId(final String namespace, final String routeName, final int ruleIndex,
                                           final String hostname, final int matchIndex) {
        String hostComponent = Objects.isNull(hostname) ? NO_HOSTNAME_PLACEHOLDER : hostname;
        String key = namespace + SLASH + routeName + "/r" + ruleIndex + "/h" + hostComponent + "/m" + matchIndex;
        return ID_PREFIX + UUID.nameUUIDFromBytes(key.getBytes(StandardCharsets.UTF_8));
    }

    /** Derive a deterministic rule ID from its parent selector ID; stays under varchar(128). */
    private String deterministicRuleId(final String selectorId, final int matchIndex) {
        return selectorId + "/rule-m" + matchIndex;
    }

    /** Exact hostnames use EQ; a wildcard is a multi-label suffix match, expressible only as REGEX. */
    private ConditionData buildHostnameCondition(final String hostname) {
        ConditionData condition = new ConditionData();
        condition.setParamType(ParamTypeEnum.DOMAIN.getName());
        if (hostname.startsWith("*.")) {
            String suffix = hostname.substring(2).replace(".", "\\.");
            condition.setOperator(OperatorEnum.REGEX.getAlias());
            condition.setParamValue("^([^.]+\\.)+" + suffix + "$");
        } else {
            condition.setOperator(OperatorEnum.EQ.getAlias());
            condition.setParamValue(hostname);
        }
        return condition;
    }

    private SelectorData buildSelectorData(final String selectorId, final String selectorName, final int sort,
                                           final List<ConditionData> conditions, final List<DivideUpstream> upstreamList) {
        return SelectorData.builder()
                .id(selectorId)
                .pluginId(String.valueOf(PluginEnum.DIVIDE.getCode()))
                .pluginName(PluginEnum.DIVIDE.getName())
                .name(selectorName)
                .sort(sort)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .enabled(true)
                .logged(false)
                .continued(true)
                .conditionList(conditions)
                .handle(GsonUtils.getInstance().toJson(upstreamList))
                .build();
    }

    /** Fields accepted by the CRD that the controller does not honour are rejected instead of silently ignored. */
    private static String ignoredRuleField(final JsonObject rule) {
        if (rule.has(RULE_RETRY) && !rule.get(RULE_RETRY).isJsonNull()) {
            return RULE_RETRY;
        }
        if (rule.has(RULE_SESSION_PERSISTENCE) && !rule.get(RULE_SESSION_PERSISTENCE).isJsonNull()) {
            return RULE_SESSION_PERSISTENCE;
        }
        JsonArray backendRefs = JsonFields.getJsonArray(rule, "backendRefs");
        if (Objects.nonNull(backendRefs)) {
            for (JsonElement element : backendRefs) {
                if (!element.isJsonObject()) {
                    continue;
                }
                JsonArray filters = JsonFields.getJsonArray(element.getAsJsonObject(), "filters");
                if (Objects.nonNull(filters) && !filters.isEmpty()) {
                    return "backendRefs[].filters";
                }
            }
        }
        return null;
    }

    /** Compile RegularExpression values with the data plane's RE2 engine so a bad pattern fails the route at parse time. */
    private static void validateRegularExpressions(final JsonObject rule) {
        JsonArray matches = JsonFields.getJsonArray(rule, "matches");
        if (Objects.isNull(matches)) {
            return;
        }
        for (int matchIndex = 0; matchIndex < matches.size(); matchIndex++) {
            if (!matches.get(matchIndex).isJsonObject()) {
                continue;
            }
            JsonObject match = matches.get(matchIndex).getAsJsonObject();
            JsonObject path = JsonFields.getJsonObject(match, FIELD_PATH);
            if (Objects.nonNull(path) && REGULAR_EXPRESSION.equals(JsonFields.getString(path, FIELD_TYPE))) {
                validateRegularExpression(matchIndex, FIELD_PATH, JsonFields.getString(path, FIELD_VALUE));
            }
            validateRegularExpressionConditions(matchIndex, match, FIELD_HEADERS);
            validateRegularExpressionConditions(matchIndex, match, FIELD_QUERY_PARAMS);
        }
    }

    private static void validateRegularExpressionConditions(final int matchIndex, final JsonObject match, final String field) {
        JsonArray conditions = JsonFields.getJsonArray(match, field);
        if (Objects.isNull(conditions)) {
            return;
        }
        for (JsonElement element : conditions) {
            if (!element.isJsonObject()) {
                continue;
            }
            JsonObject condition = element.getAsJsonObject();
            if (REGULAR_EXPRESSION.equals(JsonFields.getString(condition, FIELD_TYPE))) {
                validateRegularExpression(matchIndex, field, JsonFields.getString(condition, FIELD_VALUE));
            }
        }
    }

    private static void validateRegularExpression(final int matchIndex, final String field, final String value) {
        if (Objects.isNull(value)) {
            return;
        }
        try {
            com.google.re2j.Pattern.compile(value.trim());
        } catch (PatternSyntaxException ex) {
            throw new IllegalArgumentException("matches[" + matchIndex + "]." + field
                    + " has an invalid RegularExpression: " + ex.getMessage());
        }
    }

    private static DivideRuleHandle parseDivideRuleHandle(final JsonObject rule) {
        DivideRuleHandle handle = new DivideRuleHandle();
        handle.setLoadBalance(LoadBalanceEnum.RANDOM.getName());
        handle.setRetry(3);
        handle.setTimeout(3000L);
        if (rule.has("timeouts")) {
            JsonObject timeouts = JsonFields.getJsonObject(rule, "timeouts");
            if (Objects.isNull(timeouts)) {
                throw new IllegalArgumentException("timeouts must be an object");
            }
            Long request = durationMillis(timeouts, "request");
            Long backend = durationMillis(timeouts, "backendRequest");
            if (Objects.nonNull(request) || Objects.nonNull(backend)) {
                if (Objects.nonNull(request) && request > 0 && Objects.nonNull(backend) && backend > request) {
                    throw new IllegalArgumentException("timeouts.backendRequest exceeds timeouts.request");
                }
                handle.setRequestTimeout(Objects.requireNonNullElse(request, 0L));
                handle.setTimeout(Objects.requireNonNullElse(backend, 3000L));
            }
        }
        return handle;
    }

    private static Long durationMillis(final JsonObject timeouts, final String key) {
        if (!timeouts.has(key)) {
            return null;
        }
        JsonElement field = timeouts.get(key);
        if (!field.isJsonPrimitive() || !field.getAsJsonPrimitive().isString() || !DURATION.matcher(field.getAsString()).matches()) {
            throw new IllegalArgumentException("timeouts." + key + " must be a Gateway API duration");
        }
        Matcher parts = COMPONENT.matcher(field.getAsString());
        long millis = 0;
        while (parts.find()) {
            long multiplier = switch (parts.group(2)) {
                case "h" -> 3600000L;
                case "m" -> 60000L;
                case "s" -> 1000L;
                default -> 1L;
            };
            millis += Long.parseLong(parts.group(1)) * multiplier;
        }
        return millis;
    }

    private RuleData buildRuleData(final String ruleId, final String selectorId,
                                   final String selectorName, final List<ConditionData> conditions, final DivideRuleHandle handle) {
        return RuleData.builder()
                .id(ruleId)
                .selectorId(selectorId)
                .name(selectorName)
                .pluginName(PluginEnum.DIVIDE.getName())
                .sort(1)
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(conditions)
                .handle(GsonUtils.getInstance().toJson(handle))
                .logged(false)
                .enabled(true)
                .build();
    }

    /** Resolve backendRefs to upstream addresses; non-Service kinds, unauthorized cross-namespace refs and missing Endpoints stay unresolved (ResolvedRefs=False). */
    private BackendResolveResult parseBackendRefs(final JsonArray backendRefs, final String namespace,
                                                  final String routeName) {
        List<ResolvedBackend> backends = new ArrayList<>();
        int unresolvedCount = 0;
        int invalidWeightedShare = 0;
        String unresolvedReason = null;
        for (JsonElement element : backendRefs) {
            if (!element.isJsonObject()) {
                continue;
            }
            BackendRefOutcome outcome = resolveBackendRef(element.getAsJsonObject(), namespace, routeName);
            if (Objects.nonNull(outcome.unresolvedReason)) {
                unresolvedCount++;
                invalidWeightedShare += Math.max(0, outcome.declaredWeight);
                if (Objects.isNull(unresolvedReason)) {
                    unresolvedReason = outcome.unresolvedReason;
                }
                continue;
            }
            backends.add(new ResolvedBackend(outcome.declaredWeight, outcome.urls));
        }
        // One fail-target entry with exactly the invalid share keeps the split proportional.
        if (invalidWeightedShare > 0) {
            backends.add(new ResolvedBackend(invalidWeightedShare, List.of(FAIL_TARGET_URL)));
        }
        return new BackendResolveResult(buildUpstreams(backends), unresolvedCount, unresolvedReason);
    }

    /** Spread each backend's scaled weight over its endpoints without independently rounding their shares. */
    private List<DivideUpstream> buildUpstreams(final List<ResolvedBackend> backends) {
        // Reduce the whole ratio, including the fail target, before the per-endpoint int limit caps the scale.
        long divisor = backends.stream()
                .filter(backend -> !backend.urls.isEmpty() && backend.declaredWeight > 0)
                .mapToLong(backend -> backend.declaredWeight)
                .reduce(LongMath::gcd).orElse(1L);
        long scale = weightScale(backends, divisor);
        List<DivideUpstream> upstreams = new ArrayList<>();
        for (ResolvedBackend backend : backends) {
            int count = backend.urls.size();
            if (count == 0) {
                continue;
            }
            // If the capped scale leaves less than one unit per endpoint, keeping every endpoint routable
            // increases this backend's total weight by at most count - 1 units.
            long total = Math.max(count, scale * (backend.declaredWeight / divisor));
            int perEndpointWeight = (int) (total / count);
            // If the scale was capped, distribute the remainder without losing any of the backend's weight.
            int remainder = (int) (total % count);
            for (int i = 0; i < count; i++) {
                DivideUpstream upstream = new DivideUpstream();
                upstream.setUpstreamUrl(backend.urls.get(i));
                upstream.setWeight(perEndpointWeight + (i < remainder ? 1 : 0));
                upstream.setProtocol("http://");
                upstream.setWarmup(0);
                upstream.setStatus(true);
                upstream.setUpstreamHost("");
                // Constant timestamp keeps the handle json byte-identical for the unchanged-check.
                upstream.setTimestamp(0L);
                upstreams.add(upstream);
            }
        }
        return upstreams;
    }

    /** Take the LCM of the reduced weight/count denominators, bounded by the largest safe int weight per endpoint. */
    private static long weightScale(final List<ResolvedBackend> backends, final long divisor) {
        long scale = 1;
        long maxScale = Long.MAX_VALUE;
        for (ResolvedBackend backend : backends) {
            int count = backend.urls.size();
            if (count == 0 || backend.declaredWeight <= 0) {
                continue;
            }
            long weight = backend.declaredWeight / divisor;
            long denominator = count / LongMath.gcd(count, weight);
            long factor = denominator / LongMath.gcd(denominator, scale);
            maxScale = Math.min(maxScale, (long) Integer.MAX_VALUE * count / weight);
            scale = Math.min(maxScale, LongMath.saturatedMultiply(scale, factor));
        }
        return scale;
    }

    /** Resolve one backendRef into upstream URLs or the Gateway API reason of its failure. */
    private BackendRefOutcome resolveBackendRef(final JsonObject backendRef, final String namespace,
                                                final String routeName) {
        String serviceName = JsonFields.getString(backendRef, FIELD_NAME);
        if (Objects.isNull(serviceName)) {
            return BackendRefOutcome.ok(List.of(), 0);
        }
        // An omitted weight defaults to 1
        int weight = backendRef.has("weight") && backendRef.get("weight").isJsonPrimitive()
                ? backendRef.get("weight").getAsInt() : 1;
        String backendNamespace = JsonFields.getString(backendRef, "namespace");
        if (Objects.isNull(backendNamespace)) {
            backendNamespace = namespace;
        }
        if (!GatewayApiConstants.isServiceRef(backendRef)) {
            LOG.warn("HTTPRoute {}/{} backendRef to group '{}' kind '{}' is not supported, only core Service",
                    namespace, routeName, JsonFields.getString(backendRef, "group"),
                    JsonFields.getString(backendRef, "kind"));
            return BackendRefOutcome.unresolved(GatewayApiConstants.REASON_INVALID_KIND, weight);
        }
        if (!backendNamespace.equals(namespace)
                && !ReferenceGrants.isGranted(referenceGrantLister, backendNamespace, namespace,
                GatewayApiConstants.CORE_API_GROUP, GatewayApiConstants.SERVICE_KIND, serviceName)) {
            LOG.warn("HTTPRoute {}/{} backendRef to Service {}/{} is not permitted by a ReferenceGrant",
                    namespace, routeName, backendNamespace, serviceName);
            return BackendRefOutcome.unresolved(GatewayApiConstants.REASON_REF_NOT_PERMITTED, weight);
        }
        ResolvedEndpoints resolvedEndpoints = resolveEndpoints(backendNamespace, serviceName);
        // Endpoints existed but yielded no ready address → treat as unresolved
        if (resolvedEndpoints.readyIps.isEmpty()) {
            LOG.warn("Cannot find ready endpoints for service {}/{}", backendNamespace, serviceName);
            return BackendRefOutcome.unresolved(GatewayApiConstants.REASON_BACKEND_NOT_FOUND, weight);
        }
        V1Service service = serviceLister.namespace(backendNamespace).get(serviceName);
        Long targetPort = resolveTargetPort(service, resolvedEndpoints.endpointPorts,
                resolvedEndpoints.endpointPortsByName, JsonFields.getLong(backendRef, FIELD_PORT),
                namespace, routeName, backendNamespace, serviceName);
        if (Objects.isNull(targetPort)) {
            return BackendRefOutcome.unresolved(GatewayApiConstants.REASON_BACKEND_NOT_FOUND, weight);
        }
        // Spec: weight 0 removes the backend from rotation.
        if (weight == 0) {
            return BackendRefOutcome.ok(List.of(), 0);
        }
        List<String> urls = new ArrayList<>();
        for (String ip : resolvedEndpoints.readyIps) {
            urls.add(formatUpstreamHost(ip) + ":" + targetPort);
        }
        return BackendRefOutcome.ok(urls, weight);
    }

    /**
     * Resolve ready pod addresses and exposed ports for a Service. EndpointSlices selected by
     * the kubernetes.io/service-name label are authoritative when at least one slice exists;
     * the deprecated Endpoints object remains only as a fallback for Services without slices.
     */
    private ResolvedEndpoints resolveEndpoints(final String namespace, final String serviceName) {
        ResolvedEndpoints result = new ResolvedEndpoints();
        List<V1EndpointSlice> slices = matchingEndpointSlices(namespace, serviceName);
        if (!slices.isEmpty()) {
            collectEndpointSliceData(slices, result);
            return result;
        }
        V1Endpoints endpoints = endpointsLister.namespace(namespace).get(serviceName);
        if (Objects.nonNull(endpoints)) {
            collectEndpointsData(endpoints, result);
        }
        return result;
    }

    private List<V1EndpointSlice> matchingEndpointSlices(final String namespace, final String serviceName) {
        List<V1EndpointSlice> slices = endpointSliceLister.namespace(namespace).list();
        if (CollectionUtils.isEmpty(slices)) {
            return List.of();
        }
        List<V1EndpointSlice> matched = new ArrayList<>();
        for (V1EndpointSlice slice : slices) {
            if (Objects.isNull(slice) || Objects.isNull(slice.getMetadata())) {
                continue;
            }
            String sliceNamespace = slice.getMetadata().getNamespace();
            Map<String, String> labels = slice.getMetadata().getLabels();
            boolean namespaceMatches = Objects.isNull(sliceNamespace) || namespace.equals(sliceNamespace);
            if (namespaceMatches && Objects.nonNull(labels)
                    && serviceName.equals(labels.get(GatewayApiConstants.ENDPOINT_SLICE_SERVICE_LABEL))) {
                matched.add(slice);
            }
        }
        return matched;
    }

    private void collectEndpointSliceData(final List<V1EndpointSlice> slices, final ResolvedEndpoints result) {
        for (V1EndpointSlice slice : slices) {
            String addressType = slice.getAddressType();
            if (Objects.nonNull(addressType) && !ADDRESS_TYPE_IPV4.equals(addressType) && !ADDRESS_TYPE_IPV6.equals(addressType)) {
                LOG.warn("EndpointSlice {}/{} has unsupported addressType '{}', only IPv4 and IPv6 are resolved",
                        slice.getMetadata().getNamespace(), slice.getMetadata().getName(), addressType);
                continue;
            }
            if (Objects.nonNull(slice.getPorts())) {
                for (DiscoveryV1EndpointPort port : slice.getPorts()) {
                    recordEndpointPort(result, port.getPort(), port.getName(), port.getProtocol());
                }
            }
            if (Objects.isNull(slice.getEndpoints())) {
                continue;
            }
            for (V1Endpoint endpoint : slice.getEndpoints()) {
                if (isEndpointReady(endpoint)) {
                    addReadyAddresses(endpoint, result);
                }
            }
        }
    }

    /** IPv6 literals must be bracketed in the upstream {@code host:port} authority. */
    private static String formatUpstreamHost(final String address) {
        if (address.indexOf(':') >= 0 && !address.startsWith("[")) {
            return "[" + address + "]";
        }
        return address;
    }

    private boolean isEndpointReady(final V1Endpoint endpoint) {
        if (Objects.isNull(endpoint)) {
            return false;
        }
        V1EndpointConditions conditions = endpoint.getConditions();
        // EndpointSlice semantics: an unknown (null) ready condition is interpreted as ready.
        return Objects.isNull(conditions) || !Boolean.FALSE.equals(conditions.getReady());
    }

    private void addReadyAddresses(final V1Endpoint endpoint, final ResolvedEndpoints result) {
        if (Objects.isNull(endpoint.getAddresses())) {
            return;
        }
        for (String address : endpoint.getAddresses()) {
            if (Objects.nonNull(address) && !address.isEmpty()) {
                result.readyIps.add(address);
            }
        }
    }

    private void collectEndpointsData(final V1Endpoints endpoints, final ResolvedEndpoints result) {
        if (CollectionUtils.isEmpty(endpoints.getSubsets())) {
            return;
        }
        for (V1EndpointSubset subset : endpoints.getSubsets()) {
            if (Objects.nonNull(subset.getPorts())) {
                for (CoreV1EndpointPort endpointPort : subset.getPorts()) {
                    recordEndpointPort(result, endpointPort.getPort(), endpointPort.getName(), null);
                }
            }
            if (CollectionUtils.isEmpty(subset.getAddresses())) {
                continue;
            }
            for (V1EndpointAddress address : subset.getAddresses()) {
                if (Objects.nonNull(address.getIp())) {
                    result.readyIps.add(address.getIp());
                }
            }
        }
    }

    /** Records a port under the name of its Service port, which is what Kubernetes puts there; a port without a name has the key "". */
    private void recordEndpointPort(final ResolvedEndpoints result, final Integer port, final String name, final String protocol) {
        if (Objects.isNull(port) || (Objects.nonNull(protocol) && !"TCP".equalsIgnoreCase(protocol))) {
            return;
        }
        long portNumber = port.longValue();
        result.endpointPorts.add(portNumber);
        result.endpointPortsByName.putIfAbsent(Objects.toString(name, ""), portNumber);
    }

    /**
     * Map the backendRef port to the pod port via the Service spec (targetPort numeric, or
     * named and resolved against Endpoints); without a cached Service, fall back to a
     * single-endpoint-port heuristic and report ambiguity as BackendNotFound.
     */
    private Long resolveTargetPort(final V1Service service, final Set<Long> endpointPorts,
                                   final Map<String, Long> endpointPortsByName, final Long servicePort,
                                   final String namespace, final String routeName,
                                   final String backendNamespace, final String serviceName) {
        List<V1ServicePort> servicePorts = Objects.isNull(service) || Objects.isNull(service.getSpec())
                || Objects.isNull(service.getSpec().getPorts()) ? List.of() : service.getSpec().getPorts();
        if (!servicePorts.isEmpty()) {
            V1ServicePort selected = selectServicePort(servicePorts, servicePort);
            if (Objects.isNull(selected)) {
                LOG.warn("HTTPRoute {}/{} backendRef to Service {}/{}: no service port matches {}",
                        namespace, routeName, backendNamespace, serviceName,
                        Objects.isNull(servicePort) ? "the multiple ports of the service" : servicePort);
                return null;
            }
            IntOrString targetPort = selected.getTargetPort();
            if (Objects.nonNull(targetPort) && targetPort.isInteger()) {
                return targetPort.getIntValue().longValue();
            }
            if (Objects.nonNull(targetPort)) {
                // Kubernetes looks up the named pod port itself and names the endpoint port after the Service port
                Long resolved = endpointPortsByName.get(Objects.toString(selected.getName(), ""));
                if (Objects.nonNull(resolved)) {
                    return resolved;
                }
                LOG.warn("HTTPRoute {}/{} backendRef to Service {}/{}: no endpoint port for service port {} with named targetPort '{}'",
                        namespace, routeName, backendNamespace, serviceName, selected.getPort(), targetPort.getStrValue());
                return null;
            }
            return Objects.isNull(selected.getPort()) ? null : selected.getPort().longValue();
        }
        if (endpointPorts.size() == 1) {
            return endpointPorts.iterator().next();
        }
        if (Objects.nonNull(servicePort) && (endpointPorts.isEmpty() || endpointPorts.contains(servicePort))) {
            return servicePort;
        }
        LOG.warn("HTTPRoute {}/{} backendRef to Service {}/{}: cannot map service port {} to an endpoint port {}",
                namespace, routeName, backendNamespace, serviceName, servicePort, endpointPorts);
        return null;
    }

    /** The Service port entry a backendRef port selects; required unless the Service has exactly one port. */
    private V1ServicePort selectServicePort(final List<V1ServicePort> servicePorts, final Long servicePort) {
        if (Objects.nonNull(servicePort)) {
            for (V1ServicePort port : servicePorts) {
                if (Objects.nonNull(port.getPort()) && port.getPort().longValue() == servicePort) {
                    return port;
                }
            }
            return null;
        }
        return servicePorts.size() == 1 ? servicePorts.get(0) : null;
    }

    private void appendMatchConditions(final List<ConditionData> conditions, final JsonObject match) {
        JsonObject path = JsonFields.getJsonObject(match, FIELD_PATH);
        String pathValue = JsonFields.getString(path, FIELD_VALUE);
        if (Objects.nonNull(pathValue)) {
            ConditionData pathCondition = new ConditionData();
            pathCondition.setParamType(ParamTypeEnum.URI.getName());
            String pathType = JsonFields.getString(path, FIELD_TYPE);
            if (Objects.isNull(pathType) || "PathPrefix".equals(pathType)) {
                // Prefixes match on element boundaries (/foo ≠ /foobar); raw startsWith cannot, hence regex.
                pathCondition.setOperator(OperatorEnum.REGEX.getAlias());
                pathCondition.setParamValue(prefixRegex(pathValue));
            } else {
                pathCondition.setOperator(mapPathType(pathType));
                pathCondition.setParamValue(pathValue);
            }
            conditions.add(pathCondition);
        }

        String method = JsonFields.getString(match, "method");
        if (Objects.nonNull(method)) {
            ConditionData methodCondition = new ConditionData();
            methodCondition.setParamType(ParamTypeEnum.REQUEST_METHOD.getName());
            methodCondition.setOperator(OperatorEnum.EQ.getAlias());
            methodCondition.setParamValue(method);
            conditions.add(methodCondition);
        }

        JsonArray headers = JsonFields.getJsonArray(match, FIELD_HEADERS);
        if (Objects.nonNull(headers)) {
            for (JsonElement headerElement : headers) {
                if (!headerElement.isJsonObject()) {
                    continue;
                }
                JsonObject header = headerElement.getAsJsonObject();
                ConditionData headerCondition = new ConditionData();
                headerCondition.setParamType(ParamTypeEnum.HEADER.getName());
                headerCondition.setOperator(exactOrRegex(JsonFields.getString(header, FIELD_TYPE)));
                headerCondition.setParamName(JsonFields.getString(header, FIELD_NAME));
                headerCondition.setParamValue(JsonFields.getString(header, FIELD_VALUE));
                conditions.add(headerCondition);
            }
        }

        JsonArray queryParams = JsonFields.getJsonArray(match, FIELD_QUERY_PARAMS);
        if (Objects.nonNull(queryParams)) {
            for (JsonElement queryElement : queryParams) {
                if (!queryElement.isJsonObject()) {
                    continue;
                }
                JsonObject queryParam = queryElement.getAsJsonObject();
                ConditionData queryCondition = new ConditionData();
                queryCondition.setParamType(ParamTypeEnum.QUERY.getName());
                queryCondition.setOperator(exactOrRegex(JsonFields.getString(queryParam, FIELD_TYPE)));
                queryCondition.setParamName(JsonFields.getString(queryParam, FIELD_NAME));
                queryCondition.setParamValue(JsonFields.getString(queryParam, FIELD_VALUE));
                conditions.add(queryCondition);
            }
        }
    }

    /** Anchored full-match regex for a prefix: {@code /foo} → {@code ^\Q/foo\E(/.*)?$}; root {@code /} is the catch-all. */
    private String prefixRegex(final String prefix) {
        String stripped = prefix.length() > 1 && prefix.endsWith(SLASH) ? prefix.substring(0, prefix.length() - 1) : prefix;
        if (SLASH.equals(stripped)) {
            return "^/.*$";
        }
        return "^" + Pattern.quote(stripped) + "(/.*)?$";
    }

    /** Full spec precedence packed into the sort, rule index as the final tie-break; lower sort wins. */
    private int selectorSort(final String hostname, final JsonObject match, final int ruleIndex) {
        int hostAndPath = hostnameRank(hostname) << HOSTNAME_RANK_SHIFT | pathRank(match) << PATH_RANK_SHIFT;
        int matchRank = methodRank(match) << METHOD_RANK_SHIFT | countRank(match, FIELD_HEADERS) << HEADER_RANK_SHIFT;
        int tailRank = countRank(match, FIELD_QUERY_PARAMS) << QUERY_RANK_SHIFT | Math.min(ruleIndex, RULE_RANK_MAX);
        return (hostAndPath | matchRank | tailRank) ^ SORT_SIGN_BIT;
    }

    /** Exact beats wildcard, longer wildcard suffixes beat shorter ones; no hostname sorts below both. */
    private int hostnameRank(final String hostname) {
        if (Objects.isNull(hostname)) {
            return HOSTNAME_NONE_RANK;
        }
        if (hostname.startsWith("*.")) {
            return HOSTNAME_WILDCARD_BASE - hostname.substring(2).length();
        }
        return HOSTNAME_EXACT_RANK;
    }

    /** Exact beats prefix, longer prefix beats shorter, both beat regex; the 11-bit field covers the 1024-char path maximum. */
    private int pathRank(final JsonObject match) {
        JsonObject path = JsonFields.getJsonObject(match, FIELD_PATH);
        String pathValue = JsonFields.getString(path, FIELD_VALUE);
        if (Objects.isNull(pathValue)) {
            return PATH_NONE_RANK;
        }
        String pathType = JsonFields.getString(path, FIELD_TYPE);
        if (PATH_TYPE_EXACT.equals(pathType)) {
            return PATH_EXACT_RANK;
        }
        if (REGULAR_EXPRESSION.equals(pathType)) {
            return PATH_REGEX_RANK;
        }
        int length = Math.max(1, Math.min(pathValue.length(), PATH_MAX_LENGTH));
        return PATH_PREFIX_BASE - length;
    }

    private int methodRank(final JsonObject match) {
        return Objects.isNull(JsonFields.getString(match, "method")) ? METHOD_ABSENT_RANK : METHOD_PRESENT_RANK;
    }

    /** Header/query match count rank (4 bits each, capped at 15), lower means more conditions. */
    private int countRank(final JsonObject match, final String field) {
        JsonArray array = JsonFields.getJsonArray(match, field);
        int count = Objects.isNull(array) ? 0 : Math.min(array.size(), MATCH_COUNT_RANK_BASE);
        return MATCH_COUNT_RANK_BASE - count;
    }

    private String mapPathType(final String pathType) {
        if (PATH_TYPE_EXACT.equals(pathType)) {
            return OperatorEnum.EQ.getAlias();
        }
        if (REGULAR_EXPRESSION.equals(pathType)) {
            return OperatorEnum.REGEX.getAlias();
        }
        return OperatorEnum.STARTS_WITH.getAlias();
    }

    /** Regex must map to REGEX: the MATCH judge compares by substring containment, not regex semantics. */
    private String exactOrRegex(final String matchType) {
        return REGULAR_EXPRESSION.equals(matchType) ? OperatorEnum.REGEX.getAlias() : OperatorEnum.EQ.getAlias();
    }

    /** One backendRef outcome: URLs with declared weight, or the failure reason. */
    private static final class BackendRefOutcome {

        private final List<String> urls;

        private final int declaredWeight;

        private final String unresolvedReason;

        private BackendRefOutcome(final List<String> urls, final int declaredWeight, final String unresolvedReason) {
            this.urls = urls;
            this.declaredWeight = declaredWeight;
            this.unresolvedReason = unresolvedReason;
        }

        static BackendRefOutcome ok(final List<String> urls, final int declaredWeight) {
            return new BackendRefOutcome(urls, declaredWeight, null);
        }

        static BackendRefOutcome unresolved(final String reason, final int declaredWeight) {
            return new BackendRefOutcome(List.of(), declaredWeight, reason);
        }
    }

    /** One resolved backendRef: its declared weight and the pod addresses it fans out to. */
    private static final class ResolvedBackend {

        private final int declaredWeight;

        private final List<String> urls;

        ResolvedBackend(final int declaredWeight, final List<String> urls) {
            this.declaredWeight = declaredWeight;
            this.urls = urls;
        }
    }

    /** Rule-level result; non-zero unresolvedCount means the reconciler reports ResolvedRefs=False. */
    private static final class BackendResolveResult {

        private final List<DivideUpstream> upstreams;

        private final int unresolvedCount;

        private final String unresolvedReason;

        BackendResolveResult(final List<DivideUpstream> upstreams, final int unresolvedCount,
                             final String unresolvedReason) {
            this.upstreams = upstreams;
            this.unresolvedCount = unresolvedCount;
            this.unresolvedReason = unresolvedReason;
        }
    }

    /** Route coordinates shared by every selector emitted for one rule. */
    private static final class RouteContext {

        private final String namespace;

        private final String routeName;

        private final int ruleIndex;

        private final List<IngressConfiguration> routeConfigList;

        RouteContext(final String namespace, final String routeName, final int ruleIndex,
                     final List<IngressConfiguration> routeConfigList) {
            this.namespace = namespace;
            this.routeName = routeName;
            this.ruleIndex = ruleIndex;
            this.routeConfigList = routeConfigList;
        }
    }

    /** Selector identity and sort for one (hostname, match) pair. */
    private static final class SelectorTarget {

        private final String hostname;

        private final int matchIndex;

        private final int sort;

        SelectorTarget(final String hostname, final int matchIndex, final int sort) {
            this.hostname = hostname;
            this.matchIndex = matchIndex;
            this.sort = sort;
        }
    }

    /** Conditions and rule handle emitted for one match. */
    private static final class MatchEmission {

        private final JsonObject match;

        private final int matchIndex;

        private final List<ConditionData> matchConditions;

        private final String handleJson;

        MatchEmission(final JsonObject match, final int matchIndex, final List<ConditionData> matchConditions,
                      final String handleJson) {
            this.match = match;
            this.matchIndex = matchIndex;
            this.matchConditions = matchConditions;
            this.handleJson = handleJson;
        }
    }

    /** Rule-level filters supported by ShenYu. */
    private static final class RuleFilters {

        private HeaderModifier headerModifier;

        private RedirectSpec redirect;
    }

    /** RequestHeaderModifier entries translated to the request plugin handle. */
    private static final class HeaderModifier {

        private final Map<String, String> setHeaders = new LinkedHashMap<>();

        private final Map<String, String> addHeaders = new LinkedHashMap<>();

        private final Set<String> removeHeaders = new LinkedHashSet<>();

        private boolean isEmpty() {
            return setHeaders.isEmpty() && addHeaders.isEmpty() && removeHeaders.isEmpty();
        }
    }

    /** RequestRedirect fields translated to the redirect plugin handle. */
    private static final class RedirectSpec {

        private String scheme;

        private String hostname;

        private Integer port;

        private int statusCode = DEFAULT_REDIRECT_STATUS;

        private String pathType;

        private String pathValue;
    }

    /** Ready addresses and exposed ports resolved from EndpointSlices or the legacy Endpoints fallback. */
    private static final class ResolvedEndpoints {

        private final List<String> readyIps = new ArrayList<>();

        private final Set<Long> endpointPorts = new LinkedHashSet<>();

        private final Map<String, Long> endpointPortsByName = new HashMap<>();
    }

    /** Backend resolution failures across rules; the first reason becomes the route-level one. */
    private static final class ResolveState {

        private boolean anyUnresolved;

        private String reason;

        private boolean unsupportedFilters;

        private String rejectionMessage;

        private void reject(final int ruleIndex, final String message) {
            if (Objects.isNull(rejectionMessage)) {
                rejectionMessage = "rule " + ruleIndex + ": " + message;
            }
        }
    }
}
