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

import io.kubernetes.client.extended.controller.reconciler.Reconciler;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubset;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1HTTPIngressPath;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressServiceBackend;
import io.kubernetes.client.openapi.models.V1IngressSpec;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Secret;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.collections4.MapUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.config.ssl.CertificateActivation;
import org.apache.shenyu.common.config.ssl.CertificateHosts;
import org.apache.shenyu.common.config.ssl.CertificateMaterial;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.CertificateValidationException;
import org.apache.shenyu.common.config.ssl.CertificateValidator;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyStream;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.dto.convert.selector.WebSocketUpstream;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginRoleEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSecretCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.IngressUtils;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.IngressPluginDefinition;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.parser.EndpointsUnavailableException;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.netty.tcp.SslProvider;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

import static org.apache.shenyu.common.utils.IpUtils.getZookeeperHost;
import static org.apache.shenyu.common.utils.IpUtils.isCompleteHost;
import static org.apache.shenyu.common.utils.IpUtils.replaceZookeeperHost;

/**
 * The Reconciler of Ingress.
 */
public class IngressReconciler implements Reconciler {

    private static final Logger LOG = LoggerFactory.getLogger(IngressReconciler.class);

    // ingressName serviceName selectorData ruleData
    private static Pair<Pair<String, String>, IngressConfiguration> globalDefaultBackend;

    private final Lister<V1Ingress> ingressLister;

    private final Lister<V1Secret> secretLister;

    private final ShenyuCacheRepository shenyuCacheRepository;

    private final ShenyuSniAsyncMapping shenyuSniAsyncMapping;

    private final IngressParser ingressParser;

    private final ApiClient apiClient;

    private final TlsSecretTargets tlsTargets;

    private final TlsCertificateCatalog certificateCatalog;

    /**
     * IngressReconciler Constructor.
     *
     * @param ingressInformer       ingressInformer
     * @param secretInformer        secretInformer
     * @param shenyuCacheRepository shenyuCacheRepository
     * @param shenyuSniAsyncMapping shenyuSniAsyncMapping
     * @param ingressParser         ingressParser
     * @param apiClient             apiClient
     */
    public IngressReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                             final SharedIndexInformer<V1Secret> secretInformer,
                             final ShenyuCacheRepository shenyuCacheRepository,
                             final ShenyuSniAsyncMapping shenyuSniAsyncMapping,
                             final IngressParser ingressParser,
                             final ApiClient apiClient) {
        this(ingressInformer, secretInformer, shenyuCacheRepository,
                new TlsSecretTargets(shenyuSniAsyncMapping, null, null, null, false), ingressParser, apiClient);
    }

    /**
     * IngressReconciler Constructor.
     *
     * @param ingressInformer       ingressInformer
     * @param secretInformer        secretInformer
     * @param shenyuCacheRepository shenyuCacheRepository
     * @param tlsTargets            resolved TLS certificate targets
     * @param ingressParser         ingressParser
     * @param apiClient             apiClient
     */
    public IngressReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                             final SharedIndexInformer<V1Secret> secretInformer,
                             final ShenyuCacheRepository shenyuCacheRepository,
                             final TlsSecretTargets tlsTargets,
                             final IngressParser ingressParser,
                             final ApiClient apiClient) {
        this.ingressLister = new Lister<>(ingressInformer.getIndexer());
        this.secretLister = new Lister<>(secretInformer.getIndexer());
        this.shenyuCacheRepository = shenyuCacheRepository;
        this.tlsTargets = tlsTargets;
        this.shenyuSniAsyncMapping = Optional.ofNullable(tlsTargets.shenyuSniAsyncMapping()).orElseGet(ShenyuSniAsyncMapping::new);
        this.certificateCatalog = tlsTargets.certificateCatalog();
        this.ingressParser = ingressParser;
        this.apiClient = apiClient;
        initPlugins(shenyuCacheRepository);
    }

    /**
     * Reconcile cycle.
     *
     * @param request request
     * @return reconcile result
     */
    @Override
    public Result reconcile(final Request request) {
        LOG.info("Starting to reconcile ingress {}", request);

        // Do not modify current ingress object directly
        final V1Ingress v1Ingress = this.ingressLister.namespace(request.getNamespace()).get(request.getName());
        final V1Ingress oldIngress = IngressCache.getInstance().get(request.getNamespace(), request.getName());
        if (Objects.isNull(v1Ingress)) {
            // A deleted Ingress is terminal, so its TLS refresh marker can never be consumed again.
            IngressSecretCache.getInstance().consumeTlsDirty(request.getNamespace(), request.getName());
            if (Objects.nonNull(oldIngress)) {
                // Delete ingress binding selectors
                doDeleteConfigByIngress(request, oldIngress);

                // Remove ssl config
                removeTlsByIngress(request);
                IngressSecretCache.getInstance().removeDomainByIngress(request.getNamespace(), request.getName());

                IngressCache.getInstance().remove(request.getNamespace(), request.getName());
                LOG.info("Delete selector and rule for ingress {}", request);
            } else {
                LOG.info("Cannot find ingress {}", request);
            }
            return new Result(false);
        }
        Map<String, String> annotations = getAnnotations(v1Ingress);
        if (!checkIngressClass(v1Ingress)) {
            LOG.info("IngressClass is not match {}", request);
            return new Result(false);
        }
        enablePluginsBasedOnAnnotations(v1Ingress, annotations, request);

        if (Objects.isNull(oldIngress) || needUpdate(oldIngress, v1Ingress)) {
            try {
                // Resolve all backends before replacing the last successfully applied configuration.
                V1Ingress ingressCopy = new V1IngressBuilder(v1Ingress).build();
                List<ShenyuMemoryConfig> configs = ingressParser.parse(ingressCopy, new CoreV1Api(apiClient));
                if (Objects.nonNull(oldIngress)) {
                    doDeleteConfigByIngress(request, oldIngress);
                }
                addNewIngressConfigToShenyu(v1Ingress, configs);
                // Clear the TLS refresh marker only after the new configuration was applied.
                IngressSecretCache.getInstance().consumeTlsDirty(request.getNamespace(), request.getName());
            } catch (EndpointsUnavailableException e) {
                LOG.info("Retry ingress {}: {}", request, e.getMessage());
                return new Result(true);
            } catch (IOException e) {
                LOG.error("add new ingress config error", e);
                return new Result(true);
            }
        }
        IngressCache.getInstance().put(request.getNamespace(), request.getName(), v1Ingress);
        final String serviceNamespace = Objects.requireNonNull(v1Ingress.getMetadata()).getNamespace();
        parseServiceFromIngress(v1Ingress).forEach((serviceName, port) -> {
            ServiceIngressCache.getInstance().putIngressName(serviceNamespace, serviceName,
                    new ServiceIngressRelation(request.getNamespace(), request.getName(), port));
            LOG.info("Add service cache {} for ingress {}, the backend port is {}", serviceNamespace + "/" + serviceName,
                    request.getNamespace() + "/" + request.getName(), port);
        });

        // Ensure upstream handles are populated from endpoints
        // This handles the race condition where EndpointsReconciler may have already
        // fired before ServiceIngressCache was populated during initial informer sync
        updateUpstreamFromEndpoints(v1Ingress);

        return new Result(false);
    }

    private void removeTlsByIngress(final Request request) {
        final String namespace = request.getNamespace();
        final String ingressName = request.getName();
        Set<String> sslDomainSet = IngressSecretCache.getInstance().getDomainByIngress(namespace, ingressName);
        if (Objects.isNull(sslDomainSet) || sslDomainSet.isEmpty()) {
            return;
        }
        for (String sslDomain : sslDomainSet) {
            final boolean ownsDomain = IngressSecretCache.getInstance().isDomainOwner(sslDomain, namespace, ingressName);
            IngressSecretCache.getInstance().removeTlsRevision(namespace, ingressName, sslDomain);
            IngressSecretCache.getInstance().releaseDomain(sslDomain, namespace, ingressName);
            if (IngressSecretCache.getInstance().getAndDecrementDomainNums(sslDomain) == 1) {
                removeTlsDomain(sslDomain);
            } else if (ownsDomain) {
                handOffDomain(sslDomain, namespace, ingressName);
            }
        }
    }

    private void enablePluginsBasedOnAnnotations(final V1Ingress ingress, final Map<String, String> annotations, final Request request) {
        Optional<IngressPluginDefinition> pluginDefinition = ingressParser.findPluginDefinition(ingress);
        if (pluginDefinition.isPresent()) {
            PluginData pluginData = pluginDefinition.get().pluginData(ingress, request, ingressParser.getEndpointsLister());
            if (Objects.nonNull(pluginData)) {
                shenyuCacheRepository.saveOrUpdatePluginData(pluginData);
            }
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_DUBBO_ENABLED), "true")) {
            String zookeeperUrl = getZookeeperUrl(annotations, request);
            enablePlugin(shenyuCacheRepository, PluginEnum.DUBBO, zookeeperUrl);
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED), "true")) {
            enablePlugin(shenyuCacheRepository, PluginEnum.WEB_SOCKET, null);
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_GRPC_ENABLED), "true")) {
            enablePlugin(shenyuCacheRepository, PluginEnum.GRPC, null);
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_SOFA_ENABLED), "true")) {
            String zookeeperUrl = getZookeeperUrl(annotations, request);
            enablePlugin(shenyuCacheRepository, PluginEnum.SOFA, zookeeperUrl);
        }
    }

    private void doDeleteConfigByIngress(final Request request, final V1Ingress oldIngress) {
        final Map<String, String> annotations = getAnnotations(oldIngress);
        List<String> selectorList = new ArrayList<>();
        Optional<IngressPluginDefinition> pluginDefinition = ingressParser.findPluginDefinition(oldIngress);
        if (pluginDefinition.isPresent()) {
            List<String> metadataPaths = ingressParser.findMetadataPaths(pluginDefinition.get(), oldIngress);
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), pluginDefinition.get().pluginName(),
                    metadataPaths);
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_DUBBO_ENABLED), "true")) {
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), PluginEnum.DUBBO.getName(),
                    annotations.get(IngressConstants.PLUGIN_DUBBO_CONTEXT_PATH));
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED), "true")) {
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), PluginEnum.WEB_SOCKET.getName(), "");
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_GRPC_ENABLED), "true")) {
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), PluginEnum.GRPC.getName(), "");
        } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_SOFA_ENABLED), "true")) {
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), PluginEnum.SOFA.getName(),
                    annotations.get(IngressConstants.PLUGIN_SOFA_CONTEXT_PATH));
        } else {
            selectorList = deleteSelectorByIngressName(request.getNamespace(), request.getName(), PluginEnum.DIVIDE.getName(), "");
        }
        if (Objects.nonNull(selectorList) && !selectorList.isEmpty()) {
            if (pluginDefinition.isPresent()) {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), pluginDefinition.get().pluginName());
            } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_DUBBO_ENABLED), "true")) {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), PluginEnum.DUBBO.getName());
            } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED), "true")) {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), PluginEnum.WEB_SOCKET.getName());
            } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_GRPC_ENABLED), "true")) {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), PluginEnum.GRPC.getName());
            } else if (Objects.equals(annotations.get(IngressConstants.PLUGIN_SOFA_ENABLED), "true")) {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), PluginEnum.SOFA.getName());
            } else {
                IngressSelectorCache.getInstance().remove(request.getNamespace(), request.getName(), PluginEnum.DIVIDE.getName());
            }
        }
        final String serviceNamespace = Objects.requireNonNull(oldIngress.getMetadata()).getNamespace();
        parseServiceFromIngress(oldIngress).forEach((serviceName, port) -> {
            ServiceIngressCache.getInstance().removeSpecifiedIngressName(serviceNamespace, serviceName, request.getNamespace(), request.getName());
            LOG.info("Delete service cache {} for ingress {}", serviceNamespace + "/" + serviceName, request.getNamespace() + "/" + request.getName());
        });
        deleteGlobalDefaultBackend(request.getNamespace(), request.getName());
    }

    private void deleteGlobalDefaultBackend(final String namespace, final String name) {
        if (Objects.nonNull(globalDefaultBackend) && (namespace + "/" + name).equals(globalDefaultBackend.getLeft().getLeft())) {
            globalDefaultBackend = null;
        }
    }

    private void initPlugins(final ShenyuCacheRepository shenyuCacheRepository) {
        enablePlugin(shenyuCacheRepository, PluginEnum.GLOBAL, null);
        enablePlugin(shenyuCacheRepository, PluginEnum.URI, null);
        enablePlugin(shenyuCacheRepository, PluginEnum.NETTY_HTTP_CLIENT, null);
        enablePlugin(shenyuCacheRepository, PluginEnum.DIVIDE, null);
        enablePlugin(shenyuCacheRepository, PluginEnum.GENERAL_CONTEXT, null);
    }

    private void enablePlugin(final ShenyuCacheRepository shenyuCacheRepository, final PluginEnum pluginEnum, final String zookeeperUrl) {
        PluginData pluginData = PluginData.builder()
                .id(String.valueOf(pluginEnum.getCode()))
                .name(pluginEnum.getName())
                .config(getPluginConfig(pluginEnum, zookeeperUrl))
                .role(PluginRoleEnum.SYS.getName())
                .enabled(true)
                .sort(pluginEnum.getCode())
                .build();
        shenyuCacheRepository.saveOrUpdatePluginData(pluginData);
    }

    private String getPluginConfig(final PluginEnum pluginEnum, final String zookeeperUrl) {
        switch (pluginEnum) {
            case DIVIDE:
                return "{multiSelectorHandle: 1, multiRuleHandle:0}";
            case DUBBO:
                return "{\"register\":\"" + zookeeperUrl + "\",\"multiSelectorHandle\":\"1\",\"threadpool\":\"shared\",\"corethreads\":0,\"threads\":2147483647,\"queues\":0}";
            case WEB_SOCKET:
                return "{multiSelectorHandle: 1}";
            case SOFA:
                return "{\"protocol\":\"zookeeper\",\"register\":\"" + zookeeperUrl + "\",\"threadpool\":\"shared\"}";
            case GRPC:
                return "{\"multiSelectorHandle\":\"1\",\"multiRuleHandle\":\"0\",\"threadpool\":\"shared\"}";
            default:
                return null;
        }
    }

    /**
     *  get zookeeper Url.
     * @param annotations annotations from k8s
     * @param request request
     * @return ip form of zookeeper Url
     */
    private String getZookeeperUrl(final Map<String, String> annotations, final Request request) {
        String zookeeperK8sUrl = annotations.get(IngressConstants.ZOOKEEPER_REGISTER_ADDRESS);
        String zookeeperUrl = null;
        String zookeeperK8sIpUrl = getZookeeperHost(zookeeperK8sUrl);
        if (isCompleteHost(zookeeperK8sIpUrl)) {
            zookeeperUrl = zookeeperK8sIpUrl;
        } else {
            Lister<V1Endpoints> endpointsLister = ingressParser.getEndpointsLister();
            LOG.info("endpointsLister:{}", JsonUtils.toJson(endpointsLister));
            Lister<V1Endpoints> namespace = endpointsLister.namespace(request.getNamespace());
            LOG.info("namespace:{}", JsonUtils.toJson(namespace));
            V1Endpoints v1Endpoints = namespace.get(zookeeperK8sIpUrl);
            if (Objects.isNull(v1Endpoints)) {
                LOG.info("Cannot find endpoints for zookeeper service {} in namespace {}", zookeeperK8sIpUrl, request.getNamespace());
            } else {
                List<V1EndpointSubset> subsets = v1Endpoints.getSubsets();
                if (Objects.isNull(subsets) || CollectionUtils.isEmpty(subsets)) {
                    LOG.info("Endpoints do not have subsets");
                } else {
                    for (V1EndpointSubset subset : subsets) {
                        List<V1EndpointAddress> addresses = subset.getAddresses();
                        if (Objects.isNull(addresses) || addresses.isEmpty()) {
                            continue;
                        }
                        for (V1EndpointAddress address : addresses) {
                            zookeeperUrl = address.getIp();
                        }
                    }
                }
            }
        }
        if (!isCompleteHost(zookeeperUrl)) {
            LOG.info("Please enter the correct zookeeperUrl address");
            throw new ShenyuException("zookeeper url:" + zookeeperUrl + " is is error.");
        }
        zookeeperUrl = replaceZookeeperHost(zookeeperK8sUrl, zookeeperUrl);
        return zookeeperUrl;
    }

    /**
     * Check whether the IngressClass is shenyu, check the annotation first.
     *
     * @param v1Ingress v1Ingress
     * @return boolean
     */
    private boolean checkIngressClass(final V1Ingress v1Ingress) {
        if (Objects.nonNull(v1Ingress.getMetadata())) {
            Map<String, String> annotations = v1Ingress.getMetadata().getAnnotations();
            if (Objects.nonNull(annotations)
                    && Objects.nonNull(annotations.get(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY))) {
                return IngressConstants.SHENYU_INGRESS_CLASS.equals(annotations.get(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY));
            } else {
                return Objects.nonNull(v1Ingress.getSpec()) && IngressConstants.SHENYU_INGRESS_CLASS.equals(v1Ingress.getSpec().getIngressClassName());
            }
        } else {
            return false;
        }
    }

    private List<String> deleteSelectorByIngressName(final String namespace, final String name,
                                                     final String pluginName, final String path) {
        List<String> metadataPaths = Objects.isNull(path) || path.isEmpty() ? Collections.emptyList() : Collections.singletonList(path);
        return deleteSelectorByIngressName(namespace, name, pluginName, metadataPaths);
    }

    private List<String> deleteSelectorByIngressName(final String namespace, final String name,
                                                     final String pluginName, final List<String> paths) {
        final List<String> selectorList = IngressSelectorCache.getInstance().get(namespace, name, pluginName);
        if (Objects.nonNull(selectorList) && !selectorList.isEmpty()) {
            Set<String> metadataPaths = new LinkedHashSet<>(CollectionUtils.emptyIfNull(paths));
            for (String selectorId : selectorList) {
                List<RuleData> ruleList = shenyuCacheRepository.findRuleDataList(selectorId);
                // To avoid ConcurrentModificationException, copy the ruleId to list
                List<String> ruleIdList = new ArrayList<>();
                ruleList.forEach(rule -> ruleIdList.add(rule.getId()));
                for (String path : metadataPaths) {
                    MetaData metaData = shenyuCacheRepository.findMetaData(path);
                    if (Objects.nonNull(metaData)) {
                        shenyuCacheRepository.deleteMetaData(metaData);
                    }
                }
                for (String id : ruleIdList) {
                    shenyuCacheRepository.deleteRuleData(pluginName, selectorId, id);
                }
                shenyuCacheRepository.deleteSelectorData(pluginName, selectorId);
            }
        }
        return selectorList;
    }

    /**
     * Parse the backend services referenced by the ingress, mapped to the service port selected by the ingress.
     *
     * <p>The result is keyed by service name, so when an ingress routes several paths to the same service
     * with different service ports, only the port of the first path that references the service is kept.
     * The relation cached for the ingress is therefore per service rather than per path, and an endpoint
     * update rebuilds the upstream handle of that single port for every selector of the ingress.
     *
     * @param ingress ingress resource
     * @return the backend service names mapped to the service port selected by the ingress
     */
    private Map<String, IngressBackendPort> parseServiceFromIngress(final V1Ingress ingress) {
        Map<String, IngressBackendPort> res = new HashMap<>(4);
        if (Objects.isNull(ingress) || Objects.isNull(ingress.getSpec())) {
            return res;
        }
        String namespace = Objects.requireNonNull(ingress.getMetadata()).getNamespace();
        String name = ingress.getMetadata().getName();
        String namespacedName = namespace + "/" + name;
        V1IngressServiceBackend defaultBackendService = null;
        if (Objects.nonNull(ingress.getSpec().getDefaultBackend()) && Objects.nonNull(ingress.getSpec().getDefaultBackend().getService())) {
            defaultBackendService = ingress.getSpec().getDefaultBackend().getService();
            String defaultService = defaultBackendService.getName();
            if (Objects.isNull(ingress.getSpec().getRules())) {
                if (Objects.nonNull(globalDefaultBackend)) {
                    if (globalDefaultBackend.getLeft().getLeft().equals(namespacedName)) {
                        res.put(defaultService, IngressBackendPort.from(defaultBackendService.getPort()));
                    }
                } else {
                    res.put(defaultService, IngressBackendPort.from(defaultBackendService.getPort()));
                }
                return res;
            }
        }
        if (Objects.isNull(ingress.getSpec().getRules())) {
            return res;
        }
        for (V1IngressRule rule : ingress.getSpec().getRules()) {
            if (Objects.nonNull(rule.getHttp()) && Objects.nonNull(rule.getHttp().getPaths())) {
                for (V1HTTPIngressPath path : rule.getHttp().getPaths()) {
                    if (Objects.nonNull(path.getBackend()) && Objects.nonNull(path.getBackend().getService())) {
                        V1IngressServiceBackend backendService = path.getBackend().getService();
                        res.putIfAbsent(backendService.getName(), IngressBackendPort.from(backendService.getPort()));
                    } else if (Objects.nonNull(defaultBackendService)) {
                        res.putIfAbsent(defaultBackendService.getName(), IngressBackendPort.from(defaultBackendService.getPort()));
                    }
                }
            }
        }
        return res;
    }

    private boolean needUpdate(final V1Ingress oldIngress, final V1Ingress currentIngress) {
        if (!oldIngress.equals(currentIngress)) {
            return true;
        }
        V1ObjectMeta metadata = currentIngress.getMetadata();
        return Objects.nonNull(metadata)
                && IngressSecretCache.getInstance().isTlsDirty(metadata.getNamespace(), metadata.getName());
    }

    private void addNewIngressConfigToShenyu(final V1Ingress v1Ingress, final List<ShenyuMemoryConfig> shenyuMemoryConfigList) throws IOException {
        String pluginName = getPluginName(v1Ingress);

        for (ShenyuMemoryConfig shenyuMemoryConfig : shenyuMemoryConfigList) {
            if (Objects.nonNull(shenyuMemoryConfig)) {
                processShenyuMemoryConfig(shenyuMemoryConfig, v1Ingress, pluginName);
            }
        }
    }

    private void processShenyuMemoryConfig(final ShenyuMemoryConfig shenyuMemoryConfig, final V1Ingress v1Ingress, final String pluginName) throws IOException {
        List<IngressConfiguration> routeConfigList = shenyuMemoryConfig.getRouteConfigList();

        // Process global default backend if present. The parsers build one only from an ingress without rules,
        // which has no route, so it must be handled before a configuration without routes is skipped.
        processGlobalDefaultBackend(shenyuMemoryConfig, v1Ingress, pluginName);

        if (CollectionUtils.isEmpty(routeConfigList)) {
            return;
        }

        for (IngressConfiguration routeConfig : routeConfigList) {
            SelectorData selectorData = routeConfig.getSelectorData();

            if (Objects.nonNull(selectorData)) {
                processSelectorData(routeConfig, selectorData, v1Ingress, pluginName);
            }

            List<MetaData> metaDataList = routeConfig.getMetaDataList();

            if (Objects.nonNull(metaDataList)) {
                processMetaDataList(metaDataList);
            }
        }

        // Process TLS configurations
        processTlsConfigurations(shenyuMemoryConfig, v1Ingress);
    }

    private void processSelectorData(final IngressConfiguration routeConfig, final SelectorData selectorData, final V1Ingress v1Ingress, final String pluginName) {
        selectorData.setId(IngressSelectorCache.getInstance().generateSelectorId());
        selectorData.setSort(100);
        shenyuCacheRepository.saveOrUpdateSelectorData(selectorData);

        List<RuleData> ruleDataList = routeConfig.getRuleDataList();

        if (CollectionUtils.isNotEmpty(ruleDataList)) {
            processRuleDataList(ruleDataList, selectorData);
        }

        IngressSelectorCache.getInstance().put(
                Objects.requireNonNull(v1Ingress.getMetadata()).getNamespace(),
                v1Ingress.getMetadata().getName(),
                pluginName,
                selectorData.getId()
        );
    }

    private void processRuleDataList(final List<RuleData> ruleDataList, final SelectorData selectorData) {
        for (RuleData ruleData : ruleDataList) {
            if (Objects.nonNull(ruleData)) {
                ruleData.setId(IngressSelectorCache.getInstance().generateRuleId());
                ruleData.setSelectorId(selectorData.getId());
                ruleData.setSort(100);
                shenyuCacheRepository.saveOrUpdateRuleData(ruleData);
            }
        }
    }

    private void processMetaDataList(final List<MetaData> metaDataList) {
        for (MetaData metaData : metaDataList) {
            if (Objects.nonNull(metaData)) {
                metaData.setId(IngressSelectorCache.getInstance().generateMetaDataId());
                shenyuCacheRepository.saveOrUpdateMetaData(metaData);
            }
        }
    }

    private void processGlobalDefaultBackend(final ShenyuMemoryConfig shenyuMemoryConfig, final V1Ingress v1Ingress, final String pluginName) {
        Pair<Pair<String, String>, IngressConfiguration> configurationPair = shenyuMemoryConfig.getGlobalDefaultBackend();
        if (Objects.nonNull(configurationPair)) {
            synchronized (IngressReconciler.class) {
                if (Objects.isNull(globalDefaultBackend)) {
                    // Add a default backend
                    IngressConfiguration ingressConfiguration = configurationPair.getRight();
                    SelectorData selectorData = ingressConfiguration.getSelectorData();
                    shenyuCacheRepository.saveOrUpdateSelectorData(selectorData);
                    ingressConfiguration.getRuleDataList().forEach(shenyuCacheRepository::saveOrUpdateRuleData);
                    List<MetaData> metaDataList = ingressConfiguration.getMetaDataList();
                    if (Objects.nonNull(metaDataList)) {
                        metaDataList.forEach(shenyuCacheRepository::saveOrUpdateMetaData);
                    }
                    globalDefaultBackend = configurationPair;
                    IngressSelectorCache.getInstance().put(
                            Objects.requireNonNull(v1Ingress.getMetadata()).getNamespace(),
                            v1Ingress.getMetadata().getName(),
                            pluginName,
                            selectorData.getId()
                    );
                }
            }
        }
    }

    private void processTlsConfigurations(final ShenyuMemoryConfig shenyuMemoryConfig, final V1Ingress v1Ingress) throws IOException {
        final String namespace = Objects.requireNonNull(v1Ingress.getMetadata()).getNamespace();
        final String ingressName = v1Ingress.getMetadata().getName();
        Set<String> oldDomainSet = Optional.ofNullable(IngressSecretCache.getInstance().getDomainByIngress(namespace, ingressName))
                .map(HashSet::new)
                .orElseGet(HashSet::new);
        // Read and validate every certificate before changing any state, so an unreadable stream
        // leaves the previous providers and the stored bookkeeping untouched.
        Set<String> newDomainSet = new HashSet<>();
        List<PreparedCertificate> preparedCertificates = new ArrayList<>();
        for (SslCrtAndKeyStream sslCrtAndKeyStream : CollectionUtils.emptyIfNull(shenyuMemoryConfig.getTlsConfigList())) {
            newDomainSet.add(sslCrtAndKeyStream.getDomain());
            PreparedCertificate prepared = prepareTlsCertificate(namespace, ingressName, sslCrtAndKeyStream);
            if (Objects.nonNull(prepared)) {
                preparedCertificates.add(prepared);
            }
        }

        // Keep a domain the Ingress still declares even when the parser produced no stream, for
        // example because the Secret is unreadable or because a sibling configuration carries no
        // TLS. Only the spec decides which domains the Ingress no longer wants.
        Set<String> declaredDomainSet = declaredTlsDomains(v1Ingress);
        for (String domain : oldDomainSet) {
            if (declaredDomainSet.contains(domain)) {
                newDomainSet.add(domain);
            }
        }

        for (PreparedCertificate prepared : preparedCertificates) {
            activateTlsCertificate(namespace, ingressName, prepared);
        }

        // Derive the reference counts from the stored sets: a domain that is newly stored but was
        // not counted before is incremented, so it can always be decremented exactly once when the
        // Ingress later drops it. Bookkeeping is updated only after every provider was activated.
        for (String domain : newDomainSet) {
            if (!oldDomainSet.contains(domain)) {
                IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);
            }
        }
        Set<String> removedDomainSet = new HashSet<>(oldDomainSet);
        removedDomainSet.removeAll(newDomainSet);
        for (String domain : removedDomainSet) {
            final boolean ownsDomain = IngressSecretCache.getInstance().isDomainOwner(domain, namespace, ingressName);
            IngressSecretCache.getInstance().removeTlsRevision(namespace, ingressName, domain);
            IngressSecretCache.getInstance().releaseDomain(domain, namespace, ingressName);
            if (IngressSecretCache.getInstance().getAndDecrementDomainNums(domain) == 1) {
                removeTlsDomain(domain);
            } else if (ownsDomain) {
                handOffDomain(domain, namespace, ingressName);
            }
        }

        IngressSecretCache.getInstance().putDomainByIngress(namespace, ingressName, newDomainSet);
    }

    private static Set<String> declaredTlsDomains(final V1Ingress ingress) {
        Set<String> domains = new HashSet<>();
        if (Objects.isNull(ingress.getSpec()) || CollectionUtils.isEmpty(ingress.getSpec().getTls())) {
            return domains;
        }
        for (V1IngressTLS tls : ingress.getSpec().getTls()) {
            if (Objects.nonNull(tls.getSecretName()) && CollectionUtils.isNotEmpty(tls.getHosts())) {
                domains.addAll(tls.getHosts());
            }
        }
        return domains;
    }

    private PreparedCertificate prepareTlsCertificate(final String namespace, final String ingressName,
                                                      final SslCrtAndKeyStream sslCrtAndKeyStream) throws IOException {
        final String domain = sslCrtAndKeyStream.getDomain();
        byte[] certificateChain = IngressTlsStreams.read(sslCrtAndKeyStream.getKeyCertChainInputStream());
        byte[] privateKey = IngressTlsStreams.read(sslCrtAndKeyStream.getKeyInputStream());
        CertificateMaterial material = new CertificateMaterial(domain, certificateChain, privateKey,
                "kubernetes-ingress:" + namespace + "/" + ingressName, Instant.now());
        final String revision = material.getRevision();
        if (revision.equals(IngressSecretCache.getInstance().getTlsRevision(namespace, ingressName, domain))) {
            return null;
        }
        if (revision.equals(IngressSecretCache.getInstance().getObservedTlsRevision(namespace, ingressName, domain))
                && !IngressSecretCache.getInstance().isDomainOwner(domain, namespace, ingressName)
                && IngressSecretCache.getInstance().hasDomainOwner(domain)) {
            // The Secret content is unchanged while another Ingress owns the host: skip revalidation.
            return null;
        }
        try {
            ValidatedCertificate validated = CertificateValidator.validate(material, Instant.now());
            return new PreparedCertificate(domain, revision, CertificateActivation.toProvider(validated),
                    CertificateActivation.snapshotFor(domain, validated));
        } catch (CertificateValidationException e) {
            LOG.error("Reject ssl config for domain {} from ingress {}/{}: {}", domain, namespace, ingressName, e.getMessage());
            if (Objects.nonNull(certificateCatalog)) {
                certificateCatalog.recordFailure(domain, e.getMessage());
            }
            IngressSecretCache.getInstance().putObservedTlsRevision(namespace, ingressName, domain, revision);
            return null;
        }
    }

    private boolean activateTlsCertificate(final String namespace, final String ingressName, final PreparedCertificate prepared) {
        final String domain = prepared.domain();
        // Claim only after the replacement is valid so a rejected first Ingress cannot block a
        // later valid one for the same host.
        if (!IngressSecretCache.getInstance().claimDomain(domain, namespace, ingressName)) {
            IngressSecretCache.getInstance().putObservedTlsRevision(namespace, ingressName, domain, prepared.revision());
            return false;
        }
        shenyuSniAsyncMapping.addSslProvider(domain, prepared.provider());
        if (Objects.nonNull(certificateCatalog)) {
            certificateCatalog.register(prepared.snapshot());
        }
        IngressSecretCache.getInstance().putTlsRevision(namespace, ingressName, domain, prepared.revision());
        IngressSecretCache.getInstance().putObservedTlsRevision(namespace, ingressName, domain, prepared.revision());
        LOG.info("Add ssl config for domain {}", domain);
        return true;
    }

    private boolean applyTlsCertificate(final String namespace, final String ingressName,
                                        final SslCrtAndKeyStream sslCrtAndKeyStream) throws IOException {
        final String domain = sslCrtAndKeyStream.getDomain();
        PreparedCertificate prepared = prepareTlsCertificate(namespace, ingressName, sslCrtAndKeyStream);
        if (Objects.isNull(prepared)) {
            return Objects.nonNull(IngressSecretCache.getInstance().getTlsRevision(namespace, ingressName, domain));
        }
        return activateTlsCertificate(namespace, ingressName, prepared);
    }

    private void removeTlsDomain(final String domain) {
        if (restoreDefaultCertificate(domain)) {
            LOG.info("Restore the default certificate for domain {}", domain);
            return;
        }
        shenyuSniAsyncMapping.removeSslCertificate(domain);
        if (Objects.nonNull(certificateCatalog)) {
            certificateCatalog.remove(domain);
        }
        LOG.info("Remove ssl config for domain {}", domain);
    }

    /**
     * Re-apply the certificate of another Ingress that still declares a domain whose owner went away.
     *
     * <p>The first Ingress that introduced a host keeps its provider until the last reference is
     * removed. When that owner is deleted or drops the host while another Ingress still declares it,
     * the surviving declarer must claim the domain so the mapping does not keep serving the removed
     * owner's certificate.</p>
     */
    private void handOffDomain(final String domain, final String removedNamespace, final String removedName) {
        for (V1Ingress ingress : ingressLister.list()) {
            V1ObjectMeta metadata = ingress.getMetadata();
            if (Objects.isNull(metadata) || isSameIngress(metadata, removedNamespace, removedName)
                    || !declaredTlsDomains(ingress).contains(domain) || !checkIngressClass(ingress)) {
                continue;
            }
            String secretName = secretNameForDomain(ingress, domain);
            byte[] certificateChain = secretData(metadata.getNamespace(), secretName, TlsSecretTargets.TLS_CERTIFICATE_KEY);
            byte[] privateKey = secretData(metadata.getNamespace(), secretName, TlsSecretTargets.TLS_PRIVATE_KEY_KEY);
            if (Objects.isNull(certificateChain) || Objects.isNull(privateKey)) {
                // The Secret is unreadable: keep the previous provider, a later Secret event retries.
                continue;
            }
            try {
                if (applyTlsCertificate(metadata.getNamespace(), metadata.getName(),
                        new SslCrtAndKeyStream(domain, new ByteArrayInputStream(certificateChain),
                                new ByteArrayInputStream(privateKey)))) {
                    return;
                }
            } catch (IOException e) {
                LOG.error("Cannot read the Secret of ingress {}/{} for domain {}", metadata.getNamespace(), metadata.getName(), domain);
            }
        }
    }

    private static boolean isSameIngress(final V1ObjectMeta metadata, final String namespace, final String name) {
        return namespace.equals(metadata.getNamespace()) && name.equals(metadata.getName());
    }

    private static String secretNameForDomain(final V1Ingress ingress, final String domain) {
        V1IngressSpec spec = ingress.getSpec();
        if (Objects.isNull(spec) || CollectionUtils.isEmpty(spec.getTls())) {
            return null;
        }
        for (V1IngressTLS tls : spec.getTls()) {
            if (Objects.nonNull(tls.getSecretName()) && Objects.nonNull(tls.getHosts()) && tls.getHosts().contains(domain)) {
                return tls.getSecretName();
            }
        }
        return null;
    }

    private byte[] secretData(final String namespace, final String secretName, final String key) {
        if (Objects.isNull(secretName)) {
            return null;
        }
        V1Secret secret = secretLister.namespace(namespace).get(secretName);
        if (Objects.isNull(secret) || MapUtils.isEmpty(secret.getData())) {
            return null;
        }
        return secret.getData().get(key);
    }

    private boolean restoreDefaultCertificate(final String domain) {
        if (!tlsTargets.k8sCertificateMode()) {
            return false;
        }
        byte[] certificateChain = secretData(tlsTargets.defaultSecretNamespace(), tlsTargets.defaultSecretName(),
                TlsSecretTargets.TLS_CERTIFICATE_KEY);
        byte[] privateKey = secretData(tlsTargets.defaultSecretNamespace(), tlsTargets.defaultSecretName(),
                TlsSecretTargets.TLS_PRIVATE_KEY_KEY);
        if (Objects.isNull(certificateChain) || Objects.isNull(privateKey)) {
            return false;
        }
        try {
            CertificateMaterial material = new CertificateMaterial(tlsTargets.defaultSecretName(), certificateChain,
                    privateKey, tlsTargets.secretSourceId(), Instant.now());
            ValidatedCertificate validated = CertificateValidator.validate(material, Instant.now());
            if (!CertificateHosts.matches(CertificateHosts.of(validated.getChain().get(0)), domain)) {
                return false;
            }
            shenyuSniAsyncMapping.addSslProvider(domain, CertificateActivation.toProvider(validated));
            if (Objects.nonNull(certificateCatalog)) {
                certificateCatalog.register(CertificateActivation.snapshotFor(domain, validated));
            }
            return true;
        } catch (CertificateValidationException e) {
            LOG.error("Cannot restore the default certificate for domain {}: {}", domain, e.getMessage());
            return false;
        }
    }

    private void updateUpstreamFromEndpoints(final V1Ingress v1Ingress) {
        String pluginName = getPluginName(v1Ingress);
        if (!PluginEnum.DIVIDE.getName().equals(pluginName) && !PluginEnum.WEB_SOCKET.getName().equals(pluginName)) {
            return;
        }
        Map<String, IngressBackendPort> serviceList = parseServiceFromIngress(v1Ingress);
        if (serviceList.isEmpty()) {
            return;
        }
        String namespace = Objects.requireNonNull(v1Ingress.getMetadata()).getNamespace();
        String ingressName = v1Ingress.getMetadata().getName();
        Lister<V1Endpoints> endpointsLister = ingressParser.getEndpointsLister();
        for (Map.Entry<String, IngressBackendPort> service : serviceList.entrySet()) {
            String serviceName = service.getKey();
            V1Endpoints v1Endpoints = endpointsLister.namespace(namespace).get(serviceName);
            if (Objects.isNull(v1Endpoints)) {
                LOG.info("Cannot find endpoints for service {}/{} when updating upstream", namespace, serviceName);
                continue;
            }
            List<Pair<V1EndpointAddress, String>> addresses = endpointAddresses(v1Endpoints, service.getValue());
            if (CollectionUtils.isEmpty(addresses)) {
                continue;
            }
            String handle;
            if (PluginEnum.WEB_SOCKET.getName().equals(pluginName)) {
                handle = buildWebSocketUpstreamHandle(addresses);
            } else {
                handle = buildDivideUpstreamHandle(addresses, v1Ingress.getMetadata().getAnnotations());
            }
            List<String> selectorIdList = IngressSelectorCache.getInstance().get(namespace, ingressName, pluginName);
            if (CollectionUtils.isEmpty(selectorIdList)) {
                continue;
            }
            List<SelectorData> totalSelectors = shenyuCacheRepository.findSelectorDataList(pluginName);
            if (CollectionUtils.isEmpty(totalSelectors)) {
                continue;
            }
            for (SelectorData selectorData : totalSelectors) {
                if (selectorIdList.contains(selectorData.getId())) {
                    SelectorData newSelectorData = SelectorData.builder()
                            .id(selectorData.getId())
                            .pluginId(selectorData.getPluginId())
                            .pluginName(selectorData.getPluginName())
                            .name(selectorData.getName())
                            .matchMode(selectorData.getMatchMode())
                            .type(selectorData.getType())
                            .sort(selectorData.getSort())
                            .enabled(selectorData.getEnabled())
                            .logged(selectorData.getLogged())
                            .continued(selectorData.getContinued())
                            .handle(handle)
                            .conditionList(selectorData.getConditionList())
                            .matchRestful(selectorData.getMatchRestful()).build();
                    shenyuCacheRepository.saveOrUpdateSelectorData(newSelectorData);
                    LOG.info("Updated upstream handle for selector {} of plugin {} from endpoints {}/{}",
                            selectorData.getId(), pluginName, namespace, serviceName);
                }
            }
        }
    }

    private String buildWebSocketUpstreamHandle(final List<Pair<V1EndpointAddress, String>> addresses) {
        List<WebSocketUpstream> res = new ArrayList<>();
        addresses.forEach(pair -> res.add(WebSocketUpstream.builder()
                .upstreamUrl(pair.getLeft().getIp() + ":" + pair.getRight())
                .weight(100)
                .protocol("ws://")
                .warmup(0)
                .status(true)
                .host("")
                .build()));
        return GsonUtils.getInstance().toJson(res);
    }

    private String buildDivideUpstreamHandle(final List<Pair<V1EndpointAddress, String>> addresses, final Map<String, String> annotations) {
        List<DivideUpstream> res = new ArrayList<>();
        for (int i = 0; i < addresses.size(); i++) {
            Pair<V1EndpointAddress, String> pair = addresses.get(i);
            DivideUpstream upstream = new DivideUpstream();
            upstream.setUpstreamUrl(pair.getLeft().getIp() + ":" + pair.getRight());
            upstream.setWeight(100);
            upstream.setProtocol(IngressUtils.getUpstreamProtocol(annotations, i, "http://"));
            upstream.setWarmup(0);
            upstream.setStatus(true);
            upstream.setUpstreamHost("");
            res.add(upstream);
        }
        return GsonUtils.getInstance().toJson(res);
    }

    private List<Pair<V1EndpointAddress, String>> endpointAddresses(final V1Endpoints v1Endpoints, final IngressBackendPort backendPort) {
        List<Pair<V1EndpointAddress, String>> res = new ArrayList<>();
        List<V1EndpointSubset> subsets = v1Endpoints.getSubsets();
        if (CollectionUtils.isNotEmpty(subsets)) {
            for (V1EndpointSubset subset : subsets) {
                List<CoreV1EndpointPort> ports = subset.getPorts();
                List<V1EndpointAddress> addresses = subset.getAddresses();
                if (CollectionUtils.isEmpty(ports) || CollectionUtils.isEmpty(addresses)) {
                    continue;
                }
                CoreV1EndpointPort endpointPort = IngressBackendPort.selectEndpointPort(ports, backendPort);
                if (Objects.isNull(endpointPort)) {
                    continue;
                }
                String port = endpointPort.getPort() > 0
                        ? String.valueOf(endpointPort.getPort())
                        : endpointPort.getName();
                if (Objects.isNull(port)) {
                    continue;
                }
                for (V1EndpointAddress address : addresses) {
                    if (Objects.nonNull(address.getIp())) {
                        res.add(Pair.of(address, port));
                    }
                }
            }
        }
        return res;
    }

    /**
     * Get the annotations of the ingress, an absent metadata or annotations is treated as an empty annotation map.
     *
     * @param ingress ingress resource
     * @return annotations of the ingress, never null
     */
    private Map<String, String> getAnnotations(final V1Ingress ingress) {
        if (Objects.isNull(ingress) || Objects.isNull(ingress.getMetadata())) {
            return Collections.emptyMap();
        }
        return MapUtils.emptyIfNull(ingress.getMetadata().getAnnotations());
    }

    private String getPluginName(final V1Ingress ingress) {
        Optional<IngressPluginDefinition> pluginDefinition = ingressParser.findPluginDefinition(ingress);
        if (pluginDefinition.isPresent()) {
            return pluginDefinition.get().pluginName();
        }
        Map<String, String> annotations = getAnnotations(ingress);
        String pluginName;
        String pluginDubboEnabled = annotations.get(IngressConstants.PLUGIN_DUBBO_ENABLED);
        String pluginWebSocketEnabled = annotations.get(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED);
        String pluginBrpcEnabled = annotations.get(IngressConstants.PLUGIN_BRPC_ENABLED);
        String pluginGrpcEnabled = annotations.get(IngressConstants.PLUGIN_GRPC_ENABLED);
        String pluginSofaEnabled = annotations.get(IngressConstants.PLUGIN_SOFA_ENABLED);
        if ((Boolean.TRUE.toString()).equals(pluginDubboEnabled)) {
            pluginName = PluginEnum.DUBBO.getName();
        } else if ((Boolean.TRUE.toString()).equals(pluginWebSocketEnabled)) {
            pluginName = PluginEnum.WEB_SOCKET.getName();
        } else if ((Boolean.TRUE.toString()).equals(pluginGrpcEnabled)) {
            pluginName = PluginEnum.GRPC.getName();
        } else if ((Boolean.TRUE.toString()).equals(pluginSofaEnabled)) {
            pluginName = PluginEnum.SOFA.getName();
        } else {
            pluginName = PluginEnum.DIVIDE.getName();
        }
        return pluginName;
    }

    private record PreparedCertificate(String domain, String revision, SslProvider provider, CertificateSnapshot snapshot) {
    }
}
