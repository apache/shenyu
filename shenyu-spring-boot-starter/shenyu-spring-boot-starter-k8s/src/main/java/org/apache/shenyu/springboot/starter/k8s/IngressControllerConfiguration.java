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

package org.apache.shenyu.springboot.starter.k8s;

import io.kubernetes.client.extended.controller.Controller;
import io.kubernetes.client.extended.controller.ControllerManager;
import io.kubernetes.client.extended.controller.builder.ControllerBuilder;
import io.kubernetes.client.extended.controller.builder.DefaultControllerBuilder;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.workqueue.DefaultRateLimitingQueue;
import io.kubernetes.client.extended.workqueue.RateLimitingQueue;
import io.kubernetes.client.extended.workqueue.WorkQueue;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.SharedInformerFactory;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsList;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressList;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1SecretList;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceList;
import io.kubernetes.client.util.generic.GenericKubernetesApi;
import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.config.NettyHttpProperties;
import org.apache.shenyu.common.config.ssl.CertificateHosts;
import org.apache.shenyu.common.config.ssl.CertificateActivation;
import org.apache.shenyu.common.config.ssl.CertificateMaterial;
import org.apache.shenyu.common.config.ssl.CertificateValidator;
import org.apache.shenyu.common.config.ssl.CertificateValidationException;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.k8s.parser.IngressPluginDefinition;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.reconciler.EndpointsReconciler;
import org.apache.shenyu.k8s.reconciler.IngressReconciler;
import org.apache.shenyu.k8s.reconciler.TlsSecretReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.apache.shenyu.plugin.base.cache.CommonDiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.global.subsciber.MetaDataCacheSubscriber;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.SmartLifecycle;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import reactor.netty.tcp.SslProvider;
import reactor.netty.tcp.TcpSslContextSpec;

import java.io.ByteArrayInputStream;
import java.time.Instant;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.stream.Collectors;

/**
 * The type shenyu ingress controller configuration.
 */
@Configuration
@ConditionalOnProperty(name = "shenyu.k8s.mode", havingValue = "ingress", matchIfMissing = true)
@EnableConfigurationProperties(ShenyuKubernetesControllerProperties.class)
public class IngressControllerConfiguration {

    /**
     * Controller Manager.
     *
     * @param sharedInformerFactory sharedInformerFactory
     * @param ingressController ingressController
     * @param endpointsController endpointsController
     * @param tlsSecretController tlsSecretController
     * @return Controller Manager
     */
    @Bean("controller-manager")
    public ControllerManager controllerManager(final SharedInformerFactory sharedInformerFactory,
                                               @Qualifier("ingress-controller") final Controller ingressController,
                                               @Qualifier("endpoints-controller") final Controller endpointsController,
                                               @Qualifier("tls-secret-controller") final Controller tlsSecretController) {
        return new ControllerManager(sharedInformerFactory, ingressController, endpointsController, tlsSecretController);
    }

    /**
     * Shared work queue for ingress reconciliation.
     *
     * @return the ingress work queue
     */
    @Bean("ingressWorkQueue")
    public RateLimitingQueue<Request> ingressWorkQueue() {
        return new DefaultRateLimitingQueue<>();
    }

    /**
     * Controller executor service.
     *
     * @return controller executor service
     */
    @Bean(destroyMethod = "shutdown")
    public ExecutorService ingressControllerExecutorService() {
        return Executors.newSingleThreadExecutor(runnable -> {
            Thread thread = new Thread(runnable, "shenyu-k8s-ingress-controller");
            return thread;
        });
    }

    /**
     * Controller lifecycle.
     *
     * @param controllerManager controller manager
     * @param executorService controller executor service
     * @return controller lifecycle
     */
    @Bean
    public SmartLifecycle ingressControllerLifecycle(@Qualifier("controller-manager") final ControllerManager controllerManager,
                                                      @Qualifier("ingressControllerExecutorService") final ExecutorService executorService) {
        return new ControllerManagerLifecycle(Collections.singletonList(controllerManager), executorService);
    }

    /**
     * Ingress Controller.
     *
     * @param sharedInformerFactory sharedInformerFactory
     * @param ingressReconciler ingressReconciler
     * @param properties controller properties
     * @param ingressWorkQueue shared ingress work queue
     * @return Ingress Controller
     */
    @Bean("ingress-controller")
    public Controller ingressController(final SharedInformerFactory sharedInformerFactory, final IngressReconciler ingressReconciler,
                                        final ShenyuKubernetesControllerProperties properties,
                                        @Qualifier("ingressWorkQueue") final RateLimitingQueue<Request> ingressWorkQueue) {
        DefaultControllerBuilder builder = ControllerBuilder.defaultBuilder(sharedInformerFactory);
        builder.withWorkQueue(ingressWorkQueue);
        builder = builder.watch(q -> ControllerBuilder.controllerWatchBuilder(V1Ingress.class, q)
                                .withResyncPeriod(properties.getResyncPeriod())
                                .build());
        builder.withWorkerCount(properties.getWorkerCount());
        return builder.withReconciler(ingressReconciler).withName("ingressController").build();
    }

    /**
     * Resolve the optional TLS targets once for the Secret reconciler and the default certificate.
     *
     * @param shenyuSniAsyncMappingProvider shenyuSniAsyncMappingProvider
     * @param certificateCatalogProvider certificateCatalogProvider
     * @param properties NettyHttpProperties
     * @return the resolved TLS targets
     */
    @Bean
    public TlsSecretTargets tlsSecretTargets(final ObjectProvider<ShenyuSniAsyncMapping> shenyuSniAsyncMappingProvider,
                                             final ObjectProvider<TlsCertificateCatalog> certificateCatalogProvider,
                                             final ObjectProvider<NettyHttpProperties> properties) {
        NettyHttpProperties nettyHttpProperties = Optional.ofNullable(properties.getIfAvailable()).orElse(new NettyHttpProperties());
        NettyHttpProperties.SniProperties sniProperties = nettyHttpProperties.getSni();
        return new TlsSecretTargets(shenyuSniAsyncMappingProvider.getIfAvailable(), certificateCatalogProvider.getIfAvailable(),
                sniProperties.getDefaultK8sSecretNamespace(), sniProperties.getDefaultK8sSecretName());
    }

    /**
     * TLS Secret Reconciler.
     *
     * @param ingressInformer ingressInformer
     * @param secretInformer secretInformer
     * @param ingressWorkQueue shared ingress work queue
     * @param targets optional TLS targets
     * @return TLS Secret Reconciler
     */
    @Bean
    public TlsSecretReconciler tlsSecretReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                                                   final SharedIndexInformer<V1Secret> secretInformer,
                                                   @Qualifier("ingressWorkQueue") final WorkQueue<Request> ingressWorkQueue,
                                                   final TlsSecretTargets targets) {
        return new TlsSecretReconciler(ingressInformer, secretInformer, ingressWorkQueue,
                targets.shenyuSniAsyncMapping(), targets.certificateCatalog(),
                targets.defaultSecretNamespace(), targets.defaultSecretName());
    }

    /**
     * TLS Secret Controller.
     *
     * @param sharedInformerFactory sharedInformerFactory
     * @param tlsSecretReconciler tlsSecretReconciler
     * @param properties controller properties
     * @return TLS Secret Controller
     */
    @Bean("tls-secret-controller")
    public Controller tlsSecretController(final SharedInformerFactory sharedInformerFactory, final TlsSecretReconciler tlsSecretReconciler,
                                          final ShenyuKubernetesControllerProperties properties) {
        DefaultControllerBuilder builder = ControllerBuilder.defaultBuilder(sharedInformerFactory);
        builder = builder.watch(q -> ControllerBuilder.controllerWatchBuilder(V1Secret.class, q)
                .withResyncPeriod(properties.getResyncPeriod())
                .withOnAddFilter(TlsSecretReconciler::isTlsSecret)
                .withOnDeleteFilter((secret, deleted) -> TlsSecretReconciler.isTlsSecret(secret))
                .withOnUpdateFilter((oldSecret, newSecret) -> TlsSecretReconciler.isTlsSecret(newSecret)
                        && !TlsSecretReconciler.sameData(oldSecret, newSecret))
                .build());
        builder.withWorkerCount(1);
        return builder.withReconciler(tlsSecretReconciler).withName("tlsSecretController").build();
    }

    /**
     * Ingress Reconciler.
     *
     * @param ingressInformer ingress shared informer
     * @param secretInformer secret shared informer
     * @param shenyuCacheRepository ShenyuCacheRepository
     * @param targets optional TLS targets
     * @param ingressParser IngressParser
     * @param apiClient ApiClient
     * @return Ingress Reconciler
     */
    @Bean
    public IngressReconciler ingressReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                                               final SharedIndexInformer<V1Secret> secretInformer,
                                               final ShenyuCacheRepository shenyuCacheRepository,
                                               final TlsSecretTargets targets,
                                               final IngressParser ingressParser,
                                               final ApiClient apiClient) {
        ShenyuSniAsyncMapping shenyuSniAsyncMapping = Optional.ofNullable(targets.shenyuSniAsyncMapping()).orElse(new ShenyuSniAsyncMapping());
        return new IngressReconciler(ingressInformer, secretInformer, shenyuCacheRepository, shenyuSniAsyncMapping,
                ingressParser, apiClient, targets.certificateCatalog());
    }

    /**
     * Endpoints Controller.
     *
     * @param sharedInformerFactory sharedInformerFactory
     * @param endpointsReconciler endpointsReconciler
     * @param properties controller properties
     * @return Endpoints Controller
     */
    @Bean("endpoints-controller")
    public Controller endpointsController(final SharedInformerFactory sharedInformerFactory, final EndpointsReconciler endpointsReconciler,
                                          final ShenyuKubernetesControllerProperties properties) {
        DefaultControllerBuilder builder = ControllerBuilder.defaultBuilder(sharedInformerFactory);
        builder = builder.watch(q -> ControllerBuilder.controllerWatchBuilder(V1Endpoints.class, q)
                .withResyncPeriod(properties.getResyncPeriod())
                .build());
        builder.withWorkerCount(properties.getWorkerCount());
        return builder.withReconciler(endpointsReconciler).withName("endpointsController").build();
    }

    /**
     * EndpointsReconciler.
     *
     * @param ingressInformer ingressInformer
     * @param endpointsInformer endpointsInformer
     * @param shenyuCacheRepository shenyuCacheRepository
     * @param apiClient apiClient
     * @return EndpointsReconciler
     */
    @Bean
    public EndpointsReconciler endpointsReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                                                   final SharedIndexInformer<V1Endpoints> endpointsInformer,
                                                   final ShenyuCacheRepository shenyuCacheRepository,
                                                   final ApiClient apiClient) {
        return new EndpointsReconciler(ingressInformer, endpointsInformer, shenyuCacheRepository, apiClient);
    }

    /**
     * ShenyuCacheRepository.
     *
     * @param pluginDataSubscriber CommonPluginDataSubscriber
     * @param discoveryUpstreamDataSubscriber CommonDiscoveryUpstreamDataSubscriber
     * @param metaDataSubscriber MetaDataSubscriber
     * @param metaDataCacheSubscriber MetaDataCacheSubscriber
     * @return ShenyuCacheRepository
     */
    @Bean
    public ShenyuCacheRepository shenyuCacheRepository(final CommonPluginDataSubscriber pluginDataSubscriber,
                                                       final CommonDiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber,
                                                       final MetaDataCacheSubscriber metaDataSubscriber,
                                                       final MetaDataCacheSubscriber metaDataCacheSubscriber) {
        return new ShenyuCacheRepository(pluginDataSubscriber, discoveryUpstreamDataSubscriber, metaDataSubscriber, metaDataCacheSubscriber);
    }

    /**
     * IngressParser.
     *
     * @param serviceInformer serviceInformer
     * @param endpointsInformer endpointsInformer
     * @param pluginDefinitions external plugin definitions
     * @return IngressParser
     */
    @Bean
    public IngressParser ingressParser(final SharedIndexInformer<V1Service> serviceInformer, final SharedIndexInformer<V1Endpoints> endpointsInformer,
                                       final ObjectProvider<IngressPluginDefinition> pluginDefinitions) {
        List<IngressPluginDefinition> orderedDefinitions = pluginDefinitions.orderedStream().collect(Collectors.toList());
        return new IngressParser(serviceInformer, endpointsInformer, orderedDefinitions);
    }

    /**
     * ServiceInformer.
     *
     * @param apiClient apiClient
     * @param sharedInformerFactory sharedInformerFactory
     * @return serviceInformer
     */
    @Bean
    public SharedIndexInformer<V1Service> serviceInformer(final ApiClient apiClient, final SharedInformerFactory sharedInformerFactory) {
        GenericKubernetesApi<V1Service, V1ServiceList> genericApi = new GenericKubernetesApi<>(V1Service.class,
                V1ServiceList.class, "", "v1", "services", apiClient);
        return sharedInformerFactory.sharedIndexInformerFor(genericApi, V1Service.class, 0);
    }

    /**
     * EndpointsInformer.
     *
     * @param apiClient apiClient
     * @param sharedInformerFactory sharedInformerFactory
     * @return endpointsInformer
     */
    @Bean
    public SharedIndexInformer<V1Endpoints> endpointsInformer(final ApiClient apiClient, final SharedInformerFactory sharedInformerFactory) {
        GenericKubernetesApi<V1Endpoints, V1EndpointsList> genericApi = new GenericKubernetesApi<>(V1Endpoints.class,
                V1EndpointsList.class, "", "v1", "endpoints", apiClient);
        return sharedInformerFactory.sharedIndexInformerFor(genericApi, V1Endpoints.class, 0);
    }

    /**
     * SecretInformer.
     *
     * @param apiClient apiClient
     * @param sharedInformerFactory sharedInformerFactory
     * @return secretInformer
     */
    @Bean
    public SharedIndexInformer<V1Secret> secretInformer(final ApiClient apiClient, final SharedInformerFactory sharedInformerFactory) {
        GenericKubernetesApi<V1Secret, V1SecretList> genericApi = new GenericKubernetesApi<>(V1Secret.class,
                V1SecretList.class, "", "v1", "secrets", apiClient);
        return sharedInformerFactory.sharedIndexInformerFor(genericApi, V1Secret.class, 0);
    }

    /**
     * IngressInformer.
     *
     * @param apiClient apiClient
     * @param sharedInformerFactory sharedInformerFactory
     * @return ingressInformer
     */
    @Bean
    public SharedIndexInformer<V1Ingress> ingressInformer(final ApiClient apiClient, final SharedInformerFactory sharedInformerFactory) {
        GenericKubernetesApi<V1Ingress, V1IngressList> genericApi = new GenericKubernetesApi<>(V1Ingress.class,
                V1IngressList.class, "networking.k8s.io", "v1", "ingresses", apiClient);
        return sharedInformerFactory.sharedIndexInformerFor(genericApi, V1Ingress.class, 0);
    }

    /**
     * TcpSslContextSpec.
     *
     * @param properties NettyHttpProperties
     * @param apiClient ApiClient
     * @param targets optional TLS targets
     * @return TcpSslContextSpec
     * @throws ApiException the exception when use apiClient directly
     */
    @Bean
    @ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
    public TcpSslContextSpec tcpSslContextSpec(final ObjectProvider<NettyHttpProperties> properties, final ApiClient apiClient,
                                               final TlsSecretTargets targets) throws ApiException {
        NettyHttpProperties nettyHttpProperties = Optional.ofNullable(properties.getIfAvailable()).orElse(new NettyHttpProperties());
        NettyHttpProperties.SniProperties sniProperties = nettyHttpProperties.getSni();
        if (Objects.nonNull(sniProperties) && sniProperties.getEnabled() && "k8s".equals(sniProperties.getMod())) {
            String defaultName = Optional.ofNullable(sniProperties.getDefaultK8sSecretName()).orElse("default-ingress-crt");
            String defaultNamespace = Optional.ofNullable(sniProperties.getDefaultK8sSecretNamespace()).orElse("default");
            CoreV1Api coreV1Api = new CoreV1Api(apiClient);
            V1Secret secret = coreV1Api.readNamespacedSecret(defaultName, defaultNamespace, "true");

            Map<String, byte[]> secretData = secret.getData();
            if (MapUtils.isEmpty(secretData) || Objects.isNull(secretData.get("tls.crt")) || Objects.isNull(secretData.get("tls.key"))) {
                throw new ShenyuException(String.format("Can not read cert and key from default secret %s/%s", defaultNamespace, defaultName));
            }
            byte[] certificateChain = secretData.get("tls.crt");
            byte[] privateKey = secretData.get("tls.key");
            TcpSslContextSpec defaultSpec = TcpSslContextSpec.forServer(new ByteArrayInputStream(certificateChain),
                    new ByteArrayInputStream(privateKey));
            applyDefaultCertificate(targets.shenyuSniAsyncMapping(), targets.certificateCatalog(),
                    new DefaultCertificate(defaultName, defaultNamespace, certificateChain, privateKey));
            return defaultSpec;
        }
        return TcpSslContextSpec.forServer(new ByteArrayInputStream(new byte[]{}), new ByteArrayInputStream(new byte[]{}));
    }

    private static void applyDefaultCertificate(final ShenyuSniAsyncMapping shenyuSniAsyncMapping,
                                                final TlsCertificateCatalog certificateCatalog,
                                                final DefaultCertificate certificate) {
        CertificateMaterial material = new CertificateMaterial(certificate.name(), certificate.certificateChain(),
                certificate.privateKey(), "kubernetes-secret:" + certificate.namespace() + "/" + certificate.name(), Instant.now());
        ValidatedCertificate validated;
        try {
            validated = CertificateValidator.validate(material, Instant.now());
        } catch (CertificateValidationException e) {
            throw new ShenyuException("The default TLS secret " + certificate.namespace() + "/" + certificate.name()
                    + " is unusable: " + e.getMessage(), e);
        }
        if (Objects.isNull(shenyuSniAsyncMapping)) {
            return;
        }
        SslProvider provider = CertificateActivation.toProvider(validated);
        for (String host : CertificateHosts.of(validated.getChain().get(0))) {
            shenyuSniAsyncMapping.addSslProvider(host, provider);
            if (Objects.nonNull(certificateCatalog)) {
                certificateCatalog.register(CertificateActivation.snapshotFor(host, validated));
            }
        }
    }

    /**
     * Optional TLS targets resolved from the environment.
     *
     * @param shenyuSniAsyncMapping the SNI mapping, or null when SNI is disabled
     * @param certificateCatalog the active certificate catalog, or null when unavailable
     * @param defaultSecretNamespace the default Secret namespace, or null for the built-in default
     * @param defaultSecretName the default Secret name, or null for the built-in default
     */
    public record TlsSecretTargets(ShenyuSniAsyncMapping shenyuSniAsyncMapping, TlsCertificateCatalog certificateCatalog,
                                   String defaultSecretNamespace, String defaultSecretName) {
    }

    /**
     * The default Secret certificate read at startup.
     *
     * @param name the Secret name
     * @param namespace the Secret namespace
     * @param certificateChain the PEM certificate chain
     * @param privateKey the PEM private key
     */
    private record DefaultCertificate(String name, String namespace, byte[] certificateChain, byte[] privateKey) {
    }
}
