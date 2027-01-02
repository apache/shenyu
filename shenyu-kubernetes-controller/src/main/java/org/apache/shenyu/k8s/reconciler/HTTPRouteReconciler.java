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

package org.apache.shenyu.k8s.reconciler;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import io.kubernetes.client.extended.controller.reconciler.Reconciler;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.extended.workqueue.RateLimitingQueue;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.models.V1Namespace;
import io.kubernetes.client.util.generic.dynamic.DynamicKubernetesObject;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.k8s.cache.GatewayRouteCache;
import org.apache.shenyu.k8s.common.GatewayApiConstants;
import org.apache.shenyu.k8s.common.GatewayApiOptions;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.JsonFields;
import org.apache.shenyu.k8s.common.ListenerSupport;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.common.StatusMergePatch;
import org.apache.shenyu.k8s.parser.HttpRouteParser;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Duration;
import java.time.Instant;
import java.time.format.DateTimeParseException;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Reconciler for HTTPRoute resources. Every parentRef is evaluated and reported in
 * status.parents with spec-defined rejection reasons, except parentRefs of foreign
 * controllers. Cross-namespace attachment is authorized by allowedRoutes only;
 * ReferenceGrant governs cross-namespace backendRefs (validated by {@link HttpRouteParser}).
 */
public class HTTPRouteReconciler implements Reconciler {

    private static final Logger LOG = LoggerFactory.getLogger(HTTPRouteReconciler.class);

    private static final long STATUS_PATCH_RETRY_BASE_MILLIS = 1000L;

    private static final long STATUS_PATCH_RETRY_MAX_MILLIS = 30_000L;

    private static final int STATUS_PATCH_RETRY_MAX_DOUBLINGS = 5;

    private static final String PATH_SEPARATOR = "/";

    private static final String GATEWAY_PREFIX = "Gateway ";

    private static final String FIELD_METADATA = "metadata";

    /** Serializes config apply/delete with the cluster-wide ranking; two HTTPRoute workers must not interleave a stale route snapshot with a deletion. */
    private final Object routeOrderLock = new Object();

    private final StatusPatchFailureTracker statusPatchFailures = new StatusPatchFailureTracker();

    private final Lister<DynamicKubernetesObject> httpRouteLister;

    private final Lister<DynamicKubernetesObject> gatewayLister;

    private final Lister<DynamicKubernetesObject> gatewayClassLister;

    private final Lister<V1Namespace> namespaceLister;

    private final RateLimitingQueue<Request> gatewayWorkQueue;

    private final HttpRouteParser httpRouteParser;

    private final ShenyuCacheRepository shenyuCacheRepository;

    private final ApiClient apiClient;

    /** Data-plane port and mapped listener ports; route attachment is allowed only on listeners the gateway really serves. */
    private final GatewayApiOptions options;

    public HTTPRouteReconciler(final SharedIndexInformer<DynamicKubernetesObject> httpRouteInformer,
                               final SharedIndexInformer<DynamicKubernetesObject> gatewayInformer,
                               final SharedIndexInformer<DynamicKubernetesObject> gatewayClassInformer,
                               final SharedIndexInformer<V1Namespace> namespaceInformer,
                               final HttpRouteParser httpRouteParser,
                               final ShenyuCacheRepository shenyuCacheRepository,
                               final ApiClient apiClient,
                               final int servedPort,
                               final RateLimitingQueue<Request> gatewayWorkQueue) {
        this(httpRouteInformer, gatewayInformer, gatewayClassInformer, namespaceInformer, httpRouteParser,
                shenyuCacheRepository, apiClient, GatewayApiOptions.defaults(servedPort), gatewayWorkQueue);
    }

    public HTTPRouteReconciler(final SharedIndexInformer<DynamicKubernetesObject> httpRouteInformer,
                               final SharedIndexInformer<DynamicKubernetesObject> gatewayInformer,
                               final SharedIndexInformer<DynamicKubernetesObject> gatewayClassInformer,
                               final SharedIndexInformer<V1Namespace> namespaceInformer,
                               final HttpRouteParser httpRouteParser,
                               final ShenyuCacheRepository shenyuCacheRepository,
                               final ApiClient apiClient,
                               final GatewayApiOptions options,
                               final RateLimitingQueue<Request> gatewayWorkQueue) {
        this.httpRouteLister = new Lister<>(httpRouteInformer.getIndexer());
        this.gatewayLister = new Lister<>(gatewayInformer.getIndexer());
        this.gatewayClassLister = new Lister<>(gatewayClassInformer.getIndexer());
        this.namespaceLister = new Lister<>(namespaceInformer.getIndexer());
        this.gatewayWorkQueue = gatewayWorkQueue;
        this.httpRouteParser = httpRouteParser;
        this.shenyuCacheRepository = shenyuCacheRepository;
        this.apiClient = apiClient;
        this.options = options;
    }

    @Override
    public Result reconcile(final Request request) {
        String namespace = request.getNamespace();
        String routeName = request.getName();
        LOG.debug("Starting to reconcile HTTPRoute {}/{}", namespace, routeName);

        DynamicKubernetesObject httpRoute = httpRouteLister.namespace(namespace).get(routeName);
        if (Objects.isNull(httpRoute)) {
            synchronized (routeOrderLock) {
                deleteConfig(namespace, routeName);
            }
            statusPatchFailures.clear(routeKey(namespace, routeName));
            return new Result(false);
        }

        List<ParentDecision> decisions = evaluateParents(httpRoute);
        if (decisions.isEmpty()) {
            // Not attached to any ShenYu Gateway: drop config and our status entries.
            synchronized (routeOrderLock) {
                deleteConfig(namespace, routeName);
            }
            boolean patched = removeShenyuParentStatus(httpRoute, namespace, routeName);
            return statusPatchResult(namespace, routeName, patched);
        }

        List<ParentDecision> accepted = new ArrayList<>();
        for (ParentDecision decision : decisions) {
            if (decision.accepted) {
                accepted.add(decision);
            }
        }

        ShenyuMemoryConfig config = null;
        synchronized (routeOrderLock) {
            if (accepted.isEmpty()) {
                // All ShenYu parents rejected the attachment: clean up but still report status.
                deleteConfig(namespace, routeName);
            } else {
                config = httpRouteParser.parse(httpRoute, effectiveHostnames(accepted));
                if (Objects.nonNull(config.getRuleRejectionMessage())) {
                    deleteConfig(namespace, routeName);
                } else {
                    GatewayRouteCache cache = GatewayRouteCache.getInstance();
                    Map<String, List<String>> newSelectorIds = selectorIdsByPlugin(config);
                    // read the previous snapshot before putRouteSelectors overwrites it
                    Map<String, List<String>> oldSelectorIds = routeSelectorIds(cache, namespace, routeName);
                    rankSelectorsAcrossRoutes(httpRoute, namespace, routeName, config);
                    applyConfig(config, namespace, routeName);
                    deleteStaleSelectors(namespace, routeName, oldSelectorIds, newSelectorIds);
                    for (String pluginName : GatewayApiConstants.HTTP_ROUTE_PLUGIN_NAMES) {
                        cache.putRouteSelectors(namespace, routeName, pluginName, newSelectorIds.getOrDefault(pluginName, List.of()));
                    }
                    rebindGateways(cache, namespace, routeName, accepted);
                }
            }
        }

        boolean patched = updateHTTPRouteStatus(httpRoute, decisions, config, namespace, routeName);
        return statusPatchResult(namespace, routeName, patched);
    }

    /** Requeue a failed status patch with exponential backoff until the API server accepts it. */
    private Result statusPatchResult(final String namespace, final String routeName, final boolean statusPatched) {
        String key = routeKey(namespace, routeName);
        if (statusPatched) {
            statusPatchFailures.clear(key);
            return new Result(false);
        }
        int failures = statusPatchFailures.record(key, System.currentTimeMillis());
        if (failures == 1 || (failures & (failures - 1)) == 0) {
            LOG.warn("Status patch failed {} consecutive time(s) for HTTPRoute {}/{}; {} route(s) tracked for status-patch retry",
                    failures, namespace, routeName, statusPatchFailures.size());
        }
        long delayMillis = Math.min(STATUS_PATCH_RETRY_MAX_MILLIS,
                STATUS_PATCH_RETRY_BASE_MILLIS << Math.min(failures - 1, STATUS_PATCH_RETRY_MAX_DOUBLINGS));
        return new Result(true, Duration.ofMillis(delayMillis));
    }

    private String routeKey(final String namespace, final String routeName) {
        return namespace + PATH_SEPARATOR + routeName;
    }

    private Map<String, List<String>> selectorIdsByPlugin(final ShenyuMemoryConfig config) {
        Map<String, List<String>> idsByPlugin = new LinkedHashMap<>();
        for (IngressConfiguration rc : config.getRouteConfigList()) {
            String pluginName = rc.getSelectorData().getPluginName();
            idsByPlugin.computeIfAbsent(pluginName, key -> new ArrayList<>()).add(rc.getSelectorData().getId());
        }
        return idsByPlugin;
    }

    private Map<String, List<String>> routeSelectorIds(final GatewayRouteCache cache, final String namespace,
                                                       final String routeName) {
        Map<String, List<String>> oldIds = new LinkedHashMap<>();
        for (String pluginName : GatewayApiConstants.HTTP_ROUTE_PLUGIN_NAMES) {
            oldIds.put(pluginName, Objects.requireNonNullElse(
                    cache.getRouteSelectors(namespace, routeName, pluginName), List.of()));
        }
        return oldIds;
    }

    /**
     * Re-rank selectors of every accepted HTTPRoute so cross-Route precedence follows the
     * spec (oldest creation timestamp, then namespace/name) before rule order. Other routes'
     * selectors are re-saved only when their dense sort changes (the repository skips equal data).
     */
    private void rankSelectorsAcrossRoutes(final DynamicKubernetesObject currentRoute, final String currentNamespace,
                                           final String currentName, final ShenyuMemoryConfig currentConfig) {
        List<GatewayApiRouteOrder.RouteSelectors> routes = collectRouteSelectors(
                currentRoute, currentNamespace, currentName, currentConfig);
        GatewayApiRouteOrder.assignDenseSorts(routes);
        saveRerankedSelectors(routes, currentNamespace, currentName);
    }

    private List<GatewayApiRouteOrder.RouteSelectors> collectRouteSelectors(final DynamicKubernetesObject currentRoute,
                                                                            final String currentNamespace,
                                                                            final String currentName,
                                                                            final ShenyuMemoryConfig currentConfig) {
        List<GatewayApiRouteOrder.RouteSelectors> routes = new ArrayList<>();
        boolean currentIncluded = false;
        List<DynamicKubernetesObject> cachedRoutes = Objects.requireNonNullElse(httpRouteLister.list(), List.of());
        for (DynamicKubernetesObject route : cachedRoutes) {
            if (Objects.isNull(route) || Objects.isNull(route.getMetadata())) {
                continue;
            }
            String routeNamespace = route.getMetadata().getNamespace();
            String routeName = route.getMetadata().getName();
            boolean current = currentNamespace.equals(routeNamespace) && currentName.equals(routeName);
            ShenyuMemoryConfig config = current ? currentConfig : parseAcceptedConfig(route);
            if (Objects.isNull(config)) {
                continue;
            }
            routes.add(new GatewayApiRouteOrder.RouteSelectors(routeNamespace, routeName,
                    creationTimestamp(route), selectorsOf(config)));
            currentIncluded |= current;
        }
        if (!currentIncluded) {
            routes.add(new GatewayApiRouteOrder.RouteSelectors(currentNamespace, currentName,
                    creationTimestamp(currentRoute), selectorsOf(currentConfig)));
        }
        return routes;
    }

    private void saveRerankedSelectors(final List<GatewayApiRouteOrder.RouteSelectors> routes,
                                       final String currentNamespace, final String currentName) {
        GatewayRouteCache cache = GatewayRouteCache.getInstance();
        List<SelectorData> growing = new ArrayList<>();
        List<SelectorData> shrinking = new ArrayList<>();
        for (GatewayApiRouteOrder.RouteSelectors route : routes) {
            boolean current = currentNamespace.equals(route.getNamespace()) && currentName.equals(route.getName());
            if (current) {
                continue;
            }
            Set<String> publishedIds = publishedSelectorIds(cache, route.getNamespace(), route.getName());
            if (publishedIds.isEmpty()) {
                // A route whose own reconcile has not published its selectors yet keeps its
                // ranks until that reconcile, so no selector is published without its rules.
                continue;
            }
            for (SelectorData selector : route.getSelectors()) {
                if (!publishedIds.contains(selector.getId())) {
                    continue;
                }
                SelectorData cached = shenyuCacheRepository.findSelectorData(selector.getPluginName(), selector.getId());
                Integer oldSort = Objects.isNull(cached) ? null : cached.getSort();
                int newSort = Objects.requireNonNullElse(selector.getSort(), 0);
                if (Objects.nonNull(oldSort) && oldSort == newSort) {
                    continue;
                }
                if (Objects.nonNull(oldSort) && newSort < oldSort) {
                    shrinking.add(selector);
                } else {
                    growing.add(selector);
                }
            }
        }
        // Write growing sorts from the highest to the lowest, then shrinking sorts from the
        // lowest to the highest, so no intermediate state inverts precedence between other
        // routes while their selectors are updated one by one.
        growing.sort(Comparator.comparingInt((SelectorData selector) -> Objects.requireNonNullElse(selector.getSort(), 0))
                .reversed().thenComparing(SelectorData::getId));
        shrinking.sort(Comparator.comparingInt((SelectorData selector) -> Objects.requireNonNullElse(selector.getSort(), 0))
                .thenComparing(SelectorData::getId));
        for (SelectorData selector : growing) {
            shenyuCacheRepository.saveOrUpdateSelectorData(selector);
        }
        for (SelectorData selector : shrinking) {
            shenyuCacheRepository.saveOrUpdateSelectorData(selector);
        }
    }

    private Set<String> publishedSelectorIds(final GatewayRouteCache cache, final String namespace, final String name) {
        Set<String> ids = new LinkedHashSet<>();
        for (String pluginName : GatewayApiConstants.HTTP_ROUTE_PLUGIN_NAMES) {
            List<String> selectorIds = cache.getRouteSelectors(namespace, name, pluginName);
            if (Objects.nonNull(selectorIds)) {
                ids.addAll(selectorIds);
            }
        }
        return ids;
    }

    private ShenyuMemoryConfig parseAcceptedConfig(final DynamicKubernetesObject route) {
        List<ParentDecision> accepted = new ArrayList<>();
        for (ParentDecision decision : evaluateParents(route)) {
            if (decision.accepted) {
                accepted.add(decision);
            }
        }
        if (accepted.isEmpty()) {
            return null;
        }
        ShenyuMemoryConfig config = httpRouteParser.parse(route, effectiveHostnames(accepted));
        return Objects.isNull(config.getRuleRejectionMessage()) ? config : null;
    }

    private List<SelectorData> selectorsOf(final ShenyuMemoryConfig config) {
        List<SelectorData> selectors = new ArrayList<>();
        for (IngressConfiguration rc : config.getRouteConfigList()) {
            selectors.add(rc.getSelectorData());
        }
        return selectors;
    }

    private Instant creationTimestamp(final DynamicKubernetesObject route) {
        JsonObject metadata = JsonFields.getJsonObject(route.getRaw(), FIELD_METADATA);
        String timestamp = JsonFields.getString(metadata, "creationTimestamp");
        if (Objects.isNull(timestamp)) {
            return Instant.EPOCH;
        }
        try {
            return Instant.parse(timestamp);
        } catch (DateTimeParseException ex) {
            LOG.warn("HTTPRoute {}/{} has an invalid creationTimestamp '{}'",
                    route.getMetadata().getNamespace(), route.getMetadata().getName(), timestamp, ex);
            return Instant.EPOCH;
        }
    }

    /** Union of per-parent hostname intersections; one accepting parent with no hostnames makes the route host-agnostic overall. */
    private List<String> effectiveHostnames(final List<ParentDecision> accepted) {
        Set<String> union = new LinkedHashSet<>();
        for (ParentDecision decision : accepted) {
            if (decision.hostnames.isEmpty()) {
                return List.of();
            }
            union.addAll(decision.hostnames);
        }
        return new ArrayList<>(union);
    }

    /** Rebuild route→gateway listener bindings from accepted parents; they drive attachedRoutes counts. */
    private void rebindGateways(final GatewayRouteCache cache, final String namespace, final String routeName,
                                final List<ParentDecision> accepted) {
        Set<String> affectedGateways = gatewaysForRoute(cache, namespace, routeName);
        cache.removeRouteGatewayBinding(namespace, routeName);
        for (ParentDecision decision : accepted) {
            cache.bindRouteToGateway(decision.parentNamespace, decision.parentName, decision.listenerNames,
                    namespace, routeName);
        }
        affectedGateways.addAll(gatewaysForRoute(cache, namespace, routeName));
        queueGateways(affectedGateways);
    }

    private Set<String> gatewaysForRoute(final GatewayRouteCache cache, final String namespace, final String routeName) {
        return new LinkedHashSet<>(Objects.requireNonNullElse(cache.getGatewaysForRoute(namespace, routeName), Set.of()));
    }

    /** Queue only after binding mutations so listener attachedRoutes reads the new snapshot. */
    private void queueGateways(final Set<String> gateways) {
        for (String gateway : gateways) {
            int separator = gateway.indexOf('/');
            gatewayWorkQueue.add(new Request(gateway.substring(0, separator), gateway.substring(separator + 1)));
        }
    }

    /** Evaluate every parentRef; foreign kinds/groups and other controllers' Gateways are skipped silently. */
    private List<ParentDecision> evaluateParents(final DynamicKubernetesObject httpRoute) {
        String routeNamespace = Objects.requireNonNull(httpRoute.getMetadata()).getNamespace();
        JsonObject spec = JsonFields.getJsonObject(httpRoute.getRaw(), "spec");
        JsonArray parentRefs = JsonFields.getJsonArray(spec, "parentRefs");
        List<String> routeHostnames = readStringList(JsonFields.getJsonArray(spec, "hostnames"));
        List<ParentDecision> decisions = new ArrayList<>();
        if (Objects.isNull(parentRefs)) {
            return decisions;
        }
        for (JsonElement element : parentRefs) {
            if (!element.isJsonObject()) {
                continue;
            }
            JsonObject parentRef = element.getAsJsonObject();
            String group = JsonFields.getString(parentRef, "group");
            String kind = JsonFields.getString(parentRef, "kind");
            if ((Objects.nonNull(group) && !GatewayApiConstants.GATEWAY_API_GROUP.equals(group))
                    || (Objects.nonNull(kind) && !GatewayApiConstants.GATEWAY_KIND.equals(kind))) {
                continue;
            }
            String parentName = JsonFields.getString(parentRef, "name");
            if (Objects.isNull(parentName)) {
                continue;
            }
            String parentNamespace = JsonFields.getString(parentRef, "namespace");
            if (Objects.isNull(parentNamespace)) {
                parentNamespace = routeNamespace;
            }
            DynamicKubernetesObject gateway = gatewayLister.namespace(parentNamespace).get(parentName);
            if (Objects.isNull(gateway)) {
                decisions.add(ParentDecision.rejected(parentRef, parentNamespace, parentName,
                        GatewayApiConstants.REASON_NO_MATCHING_PARENT,
                        GATEWAY_PREFIX + parentNamespace + PATH_SEPARATOR + parentName + " does not exist"));
                continue;
            }
            if (!isShenyuGateway(gateway)) {
                continue;
            }
            // allowedRoutes authorizes cross-ns parentRefs; ReferenceGrant never applies to parentRefs per spec.
            String sectionName = JsonFields.getString(parentRef, "sectionName");
            Long parentPort = JsonFields.getLong(parentRef, "port");
            decisions.add(evaluateListeners(gateway, sectionName, parentPort, routeNamespace, parentNamespace,
                    parentName, routeHostnames, parentRef));
        }
        return decisions;
    }

    /** Attach when at least one selected listener is usable, allowed and hostname-intersecting. */
    private ParentDecision evaluateListeners(final DynamicKubernetesObject gateway, final String sectionName,
                                             final Long parentPort, final String routeNamespace,
                                             final String parentNamespace, final String parentName,
                                             final List<String> routeHostnames, final JsonObject parentRef) {
        List<JsonObject> selected = ListenerSupport.selectListeners(gateway.getRaw(), sectionName, parentPort);
        if (selected.isEmpty()) {
            String message;
            if (Objects.nonNull(sectionName)) {
                message = "no listener named '" + sectionName + "' on Gateway " + parentNamespace + PATH_SEPARATOR + parentName;
                if (Objects.nonNull(parentPort)) {
                    message = message + " serving port " + parentPort;
                }
            } else if (Objects.nonNull(parentPort)) {
                message = GATEWAY_PREFIX + parentNamespace + PATH_SEPARATOR + parentName + " has no listener on port " + parentPort;
            } else {
                message = GATEWAY_PREFIX + parentNamespace + PATH_SEPARATOR + parentName + " has no listeners";
            }
            return ParentDecision.rejected(parentRef, parentNamespace, parentName,
                    GatewayApiConstants.REASON_UNSUPPORTED_VALUE, message);
        }
        Set<String> effective = new LinkedHashSet<>();
        Set<String> matchedListeners = new LinkedHashSet<>();
        boolean anyMatched = false;
        boolean notPermitted = false;
        boolean hostnameMismatch = false;
        for (JsonObject listener : selected) {
            // Must mirror the Gateway reconciler's listener usability or status and data plane diverge.
            if (!ListenerSupport.isSupportedProtocol(listener)
                    || !ListenerSupport.servesPort(listener, options.getServedPort(), options.getMappedListenerPorts())) {
                continue;
            }
            if (!ListenerSupport.allowsNamespace(listener, routeNamespace, parentNamespace, namespaceLabels(routeNamespace))
                    || !ListenerSupport.allowsKind(listener)) {
                notPermitted = true;
                continue;
            }
            List<String> intersect = ListenerSupport.intersectHostnames(ListenerSupport.hostnameOf(listener), routeHostnames);
            if (Objects.isNull(intersect)) {
                hostnameMismatch = true;
                continue;
            }
            // an empty intersection is still a match: no hostnames on either side means "any host"
            anyMatched = true;
            matchedListeners.add(ListenerSupport.nameOf(listener));
            effective.addAll(intersect);
        }
        if (anyMatched) {
            return ParentDecision.accepted(parentRef, parentNamespace, parentName, new ArrayList<>(effective),
                    matchedListeners);
        }
        if (notPermitted) {
            return ParentDecision.rejected(parentRef, parentNamespace, parentName,
                    GatewayApiConstants.REASON_NOT_ALLOWED_BY_LISTENERS,
                    "listener allowedRoutes policy does not permit routes from namespace " + routeNamespace);
        }
        if (hostnameMismatch) {
            return ParentDecision.rejected(parentRef, parentNamespace, parentName,
                    GatewayApiConstants.REASON_NO_MATCHING_LISTENER_HOSTNAME,
                    "route hostnames do not intersect any listener hostname");
        }
        return ParentDecision.rejected(parentRef, parentNamespace, parentName,
                GatewayApiConstants.REASON_UNSUPPORTED_VALUE,
                "no listener with a supported protocol (HTTP) on a served port (serving " + options.getServedPort() + ")");
    }

    private Map<String, String> namespaceLabels(final String namespace) {
        V1Namespace resource = namespaceLister.get(namespace);
        if (Objects.isNull(resource) || Objects.isNull(resource.getMetadata())) {
            return null;
        }
        return Objects.requireNonNullElse(resource.getMetadata().getLabels(), Map.of());
    }

    private List<String> readStringList(final JsonArray array) {
        List<String> result = new ArrayList<>();
        if (Objects.nonNull(array)) {
            for (JsonElement element : array) {
                if (element.isJsonPrimitive()) {
                    result.add(element.getAsString());
                }
            }
        }
        return result;
    }

    private boolean isShenyuGateway(final DynamicKubernetesObject gateway) {
        return GatewayClassReconciler.isShenyuGateway(gateway, gatewayClassLister);
    }

    private void applyConfig(final ShenyuMemoryConfig config, final String namespace, final String routeName) {
        for (IngressConfiguration routeConfig : config.getRouteConfigList()) {
            shenyuCacheRepository.saveOrUpdateSelectorData(routeConfig.getSelectorData());
            if (CollectionUtils.isNotEmpty(routeConfig.getRuleDataList())) {
                shenyuCacheRepository.saveOrUpdateRuleData(routeConfig.getRuleDataList().get(0));
            }
        }
        LOG.debug("HTTPRoute {}/{}: applied {} selector(s)", namespace, routeName, config.getRouteConfigList().size());
    }

    /** Delete selectors gone from the current parse; runs after the new config applies so a live interval never goes unmatched. */
    private void deleteStaleSelectors(final String namespace, final String routeName,
                                      final Map<String, List<String>> oldSelectorIds,
                                      final Map<String, List<String>> newSelectorIds) {
        for (String pluginName : GatewayApiConstants.HTTP_ROUTE_PLUGIN_NAMES) {
            Set<String> stale = new LinkedHashSet<>(oldSelectorIds.getOrDefault(pluginName, List.of()));
            stale.removeAll(newSelectorIds.getOrDefault(pluginName, List.of()));
            for (String selectorId : stale) {
                shenyuCacheRepository.deleteSelectorWithRules(pluginName, selectorId);
                LOG.info("HTTPRoute {}/{}: removed stale {} selector {}", namespace, routeName, pluginName, selectorId);
            }
        }
    }

    private void deleteConfig(final String namespace, final String routeName) {
        GatewayRouteCache cache = GatewayRouteCache.getInstance();
        for (String pluginName : GatewayApiConstants.HTTP_ROUTE_PLUGIN_NAMES) {
            List<String> selectorIds = cache.removeRouteSelectors(namespace, routeName, pluginName);
            if (Objects.isNull(selectorIds)) {
                continue;
            }
            for (String selectorId : selectorIds) {
                shenyuCacheRepository.deleteSelectorWithRules(pluginName, selectorId);
                LOG.info("HTTPRoute {}/{}: deleted {} selector {}", namespace, routeName, pluginName, selectorId);
            }
        }
        Set<String> affectedGateways = gatewaysForRoute(cache, namespace, routeName);
        cache.removeRouteGatewayBinding(namespace, routeName);
        queueGateways(affectedGateways);
    }

    private boolean updateHTTPRouteStatus(final DynamicKubernetesObject httpRoute, final List<ParentDecision> decisions,
                                          final ShenyuMemoryConfig config, final String namespace, final String routeName) {
        Long generation = JsonFields.getLong(JsonFields.getJsonObject(httpRoute.getRaw(), FIELD_METADATA), "generation");
        JsonArray desiredParents = new JsonArray();
        for (ParentDecision decision : decisions) {
            desiredParents.add(buildParentStatus(decision, config, generation));
        }

        JsonObject raw = httpRoute.getRaw();
        JsonObject currentStatus = JsonFields.getJsonObject(raw, "status");
        if (Objects.nonNull(currentStatus)) {
            JsonArray existingParents = JsonFields.getJsonArray(currentStatus, "parents");
            retainForeignParentEntries(existingParents, desiredParents);
            if (existingStatusMatches(existingParents, desiredParents)) {
                return true;
            }
            preserveTransitionTimes(existingParents, desiredParents);
        }

        JsonObject status = new JsonObject();
        status.add("parents", desiredParents);
        return sendStatusPatch(httpRoute, namespace, routeName, status);
    }

    private JsonObject buildParentStatus(final ParentDecision decision, final ShenyuMemoryConfig config,
                                         final Long generation) {
        JsonObject parentRefStatus = new JsonObject();
        parentRefStatus.addProperty("group", GatewayApiConstants.GATEWAY_API_GROUP);
        parentRefStatus.addProperty("kind", GatewayApiConstants.GATEWAY_KIND);
        parentRefStatus.addProperty("namespace", decision.parentNamespace);
        parentRefStatus.addProperty("name", decision.parentName);
        String sectionName = JsonFields.getString(decision.parentRef, "sectionName");
        if (Objects.nonNull(sectionName)) {
            parentRefStatus.addProperty("sectionName", sectionName);
        }
        Long parentPort = JsonFields.getLong(decision.parentRef, "port");
        if (Objects.nonNull(parentPort)) {
            parentRefStatus.addProperty("port", parentPort);
        }

        JsonObject parent = new JsonObject();
        parent.add("parentRef", parentRefStatus);
        parent.addProperty("controllerName", GatewayApiConstants.SHENYU_CONTROLLER_NAME);
        parent.add("conditions", buildStatusConditions(decision, config, generation));
        return parent;
    }

    private JsonArray buildStatusConditions(final ParentDecision decision, final ShenyuMemoryConfig config,
                                            final Long generation) {
        JsonArray conditions = new JsonArray();

        String rejectionMessage = Objects.isNull(config) ? null : config.getRuleRejectionMessage();
        if (!decision.accepted) {
            conditions.add(buildCondition(GatewayApiConstants.CONDITION_ACCEPTED, "False", decision.reason,
                    decision.message, generation));
        } else if (Objects.nonNull(rejectionMessage)) {
            conditions.add(buildCondition(GatewayApiConstants.CONDITION_ACCEPTED, "False",
                    GatewayApiConstants.REASON_UNSUPPORTED_VALUE, rejectionMessage, generation));
        } else {
            conditions.add(buildCondition(GatewayApiConstants.CONDITION_ACCEPTED, "True", "Accepted",
                    "HTTPRoute is accepted by the ShenYu Gateway", generation));
        }

        boolean resolved = Objects.isNull(config) || config.isAllBackendsResolved();
        if (resolved) {
            conditions.add(buildCondition(GatewayApiConstants.CONDITION_RESOLVED_REFS, "True", "ResolvedRefs",
                    "All references have been resolved", generation));
        } else {
            String reason = Objects.nonNull(config.getUnresolvedReason())
                    ? config.getUnresolvedReason() : GatewayApiConstants.REASON_BACKEND_NOT_FOUND;
            conditions.add(buildCondition(GatewayApiConstants.CONDITION_RESOLVED_REFS, "False", reason,
                    "Some services were not found or not permitted", generation));
        }
        return conditions;
    }

    private static JsonObject buildCondition(final String type, final String status, final String reason,
                                             final String message, final Long observedGeneration) {
        JsonObject condition = new JsonObject();
        condition.addProperty("type", type);
        condition.addProperty("status", status);
        condition.addProperty("reason", reason);
        condition.addProperty("message", message);
        if (Objects.nonNull(observedGeneration)) {
            condition.addProperty("observedGeneration", observedGeneration);
        }
        condition.addProperty("lastTransitionTime", java.time.Instant.now().toString());
        return condition;
    }

    /** No-op patches must be skipped: each bumps resourceVersion and re-enqueues the route forever. */
    private boolean existingStatusMatches(final JsonArray existingParents, final JsonArray desiredParents) {
        if (Objects.isNull(existingParents) || existingParents.size() != desiredParents.size()) {
            return false;
        }
        List<JsonObject> unmatched = new ArrayList<>();
        for (JsonElement element : existingParents) {
            if (element.isJsonObject()) {
                unmatched.add(element.getAsJsonObject());
            }
        }
        for (JsonElement desiredElement : desiredParents) {
            JsonObject desired = desiredElement.getAsJsonObject();
            boolean found = false;
            for (int i = 0; i < unmatched.size(); i++) {
                JsonObject existing = unmatched.get(i);
                if (sameParentRef(JsonFields.getJsonObject(existing, "parentRef"),
                        JsonFields.getJsonObject(desired, "parentRef"))
                        && Objects.equals(JsonFields.getString(desired, "controllerName"),
                        JsonFields.getString(existing, "controllerName"))
                        && conditionsMatch(JsonFields.getJsonArray(existing, "conditions"),
                        JsonFields.getJsonArray(desired, "conditions"))) {
                    unmatched.remove(i);
                    found = true;
                    break;
                }
            }
            if (!found) {
                return false;
            }
        }
        return true;
    }

    private boolean sameParentRef(final JsonObject existing, final JsonObject desired) {
        if (Objects.isNull(existing) || Objects.isNull(desired)) {
            return false;
        }
        return Objects.equals(JsonFields.getString(existing, "namespace"), JsonFields.getString(desired, "namespace"))
                && Objects.equals(JsonFields.getString(existing, "name"), JsonFields.getString(desired, "name"))
                && Objects.equals(JsonFields.getString(existing, "sectionName"), JsonFields.getString(desired, "sectionName"))
                && Objects.equals(JsonFields.getLong(existing, "port"), JsonFields.getLong(desired, "port"));
    }

    private boolean conditionsMatch(final JsonArray existing, final JsonArray desired) {
        if (Objects.isNull(existing) || Objects.isNull(desired) || existing.size() != desired.size()) {
            return false;
        }
        for (JsonElement desiredElement : desired) {
            JsonObject desiredCondition = desiredElement.getAsJsonObject();
            boolean found = false;
            for (JsonElement existingElement : existing) {
                JsonObject existingCondition = existingElement.getAsJsonObject();
                boolean reasonMatters = "False".equals(JsonFields.getString(desiredCondition, "status"));
                boolean reasonMatches = !reasonMatters || Objects.equals(
                        JsonFields.getString(existingCondition, "reason"), JsonFields.getString(desiredCondition, "reason"));
                if (Objects.equals(JsonFields.getString(existingCondition, "type"), JsonFields.getString(desiredCondition, "type"))
                        && Objects.equals(JsonFields.getString(existingCondition, "status"), JsonFields.getString(desiredCondition, "status"))
                        && Objects.equals(JsonFields.getLong(existingCondition, "observedGeneration"),
                        JsonFields.getLong(desiredCondition, "observedGeneration"))
                        && reasonMatches) {
                    found = true;
                    break;
                }
            }
            if (!found) {
                return false;
            }
        }
        return true;
    }

    /** Keep lastTransitionTime of unchanged conditions; it advances only on real transitions. */
    private void preserveTransitionTimes(final JsonArray existingParents, final JsonArray desiredParents) {
        for (JsonElement desiredElement : desiredParents) {
            JsonObject desired = desiredElement.getAsJsonObject();
            JsonObject desiredRef = JsonFields.getJsonObject(desired, "parentRef");
            JsonArray desiredConditions = JsonFields.getJsonArray(desired, "conditions");
            for (JsonElement existingElement : existingParents) {
                JsonObject existing = existingElement.getAsJsonObject();
                if (!GatewayApiConstants.SHENYU_CONTROLLER_NAME.equals(JsonFields.getString(existing, "controllerName"))) {
                    continue;
                }
                if (!sameParentRef(JsonFields.getJsonObject(existing, "parentRef"), desiredRef)) {
                    continue;
                }
                JsonArray existingConditions = JsonFields.getJsonArray(existing, "conditions");
                if (Objects.isNull(existingConditions) || Objects.isNull(desiredConditions)) {
                    continue;
                }
                for (JsonElement desiredConditionElement : desiredConditions) {
                    JsonObject desiredCondition = desiredConditionElement.getAsJsonObject();
                    for (JsonElement existingConditionElement : existingConditions) {
                        JsonObject existingCondition = existingConditionElement.getAsJsonObject();
                        if (Objects.equals(JsonFields.getString(existingCondition, "type"), JsonFields.getString(desiredCondition, "type"))
                                && Objects.equals(JsonFields.getString(existingCondition, "status"), JsonFields.getString(desiredCondition, "status"))
                                && Objects.nonNull(JsonFields.getString(existingCondition, "lastTransitionTime"))) {
                            desiredCondition.addProperty("lastTransitionTime",
                                    JsonFields.getString(existingCondition, "lastTransitionTime"));
                            break;
                        }
                    }
                }
            }
        }
    }

    /** Foreign parents must ride in the patch body: merge patch replaces the array wholesale. */
    private void retainForeignParentEntries(final JsonArray existingParents, final JsonArray desiredParents) {
        if (Objects.isNull(existingParents)) {
            return;
        }
        for (JsonElement element : existingParents) {
            if (!element.isJsonObject()) {
                continue;
            }
            JsonObject parent = element.getAsJsonObject();
            if (!GatewayApiConstants.SHENYU_CONTROLLER_NAME.equals(JsonFields.getString(parent, "controllerName"))) {
                desiredParents.add(element);
            }
        }
    }

    /** Remove ShenYu's parents entries, preserving other controllers'. */
    private boolean removeShenyuParentStatus(final DynamicKubernetesObject httpRoute, final String namespace,
                                             final String routeName) {
        JsonObject status = JsonFields.getJsonObject(httpRoute.getRaw(), "status");
        JsonArray existingParents = JsonFields.getJsonArray(status, "parents");
        if (Objects.isNull(existingParents)) {
            return true;
        }
        JsonArray kept = new JsonArray();
        boolean hasShenyuEntry = false;
        for (JsonElement element : existingParents) {
            if (!element.isJsonObject()) {
                continue;
            }
            JsonObject parent = element.getAsJsonObject();
            if (GatewayApiConstants.SHENYU_CONTROLLER_NAME.equals(JsonFields.getString(parent, "controllerName"))) {
                hasShenyuEntry = true;
            } else {
                kept.add(parent);
            }
        }
        if (!hasShenyuEntry) {
            return true;
        }
        JsonObject newStatus = new JsonObject();
        newStatus.add("parents", kept);
        return sendStatusPatch(httpRoute, namespace, routeName, newStatus);
    }

    private boolean sendStatusPatch(final DynamicKubernetesObject httpRoute, final String namespace,
                                    final String routeName, final JsonObject status) {
        JsonObject patch = new JsonObject();
        patch.addProperty("apiVersion", GatewayApiConstants.GATEWAY_API_GROUP + PATH_SEPARATOR + GatewayApiConstants.GATEWAY_API_VERSION);
        patch.addProperty("kind", GatewayApiConstants.HTTP_ROUTE_KIND);
        JsonObject metadata = new JsonObject();
        metadata.addProperty("namespace", namespace);
        metadata.addProperty("name", routeName);
        patch.add(FIELD_METADATA, metadata);
        patch.add("status", status);

        String path = "/apis/" + GatewayApiConstants.GATEWAY_API_GROUP + PATH_SEPARATOR + GatewayApiConstants.GATEWAY_API_VERSION
                + "/namespaces/" + namespace + "/httproutes/" + routeName + "/status";
        try {
            StatusMergePatch.patch(apiClient, path, patch);
            LOG.debug("Updated status of HTTPRoute {}/{}", namespace, routeName);
            return true;
        } catch (ApiException e) {
            LOG.warn("Failed to update status of HTTPRoute {}/{}: {}", namespace, routeName, e.getMessage());
            return false;
        }
    }

    /** One parentRef verdict: acceptance with hostnames/listeners, or rejection with a spec reason. */
    private static final class ParentDecision {

        private final JsonObject parentRef;

        private final String parentNamespace;

        private final String parentName;

        private final boolean accepted;

        private final String reason;

        private final String message;

        private final List<String> hostnames;

        private final Set<String> listenerNames;

        private ParentDecision(final JsonObject parentRef, final String parentNamespace, final String parentName,
                               final boolean accepted, final String reason, final String message,
                               final List<String> hostnames, final Set<String> listenerNames) {
            this.parentRef = parentRef;
            this.parentNamespace = parentNamespace;
            this.parentName = parentName;
            this.accepted = accepted;
            this.reason = reason;
            this.message = message;
            this.hostnames = hostnames;
            this.listenerNames = listenerNames;
        }

        static ParentDecision accepted(final JsonObject parentRef, final String parentNamespace, final String parentName,
                                       final List<String> hostnames, final Set<String> listenerNames) {
            return new ParentDecision(parentRef, parentNamespace, parentName, true, null, null, hostnames, listenerNames);
        }

        static ParentDecision rejected(final JsonObject parentRef, final String parentNamespace, final String parentName,
                                       final String reason, final String message) {
            return new ParentDecision(parentRef, parentNamespace, parentName, false, reason, message, List.of(), Set.of());
        }
    }
}
