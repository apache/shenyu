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

import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.workqueue.WorkQueue;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressSpec;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1SecretBuilder;
import io.netty.util.concurrent.ImmediateEventExecutor;
import io.netty.util.concurrent.Promise;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyStream;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSecretCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import reactor.netty.tcp.SslProvider;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.security.KeyPairGenerator;
import java.security.NoSuchAlgorithmException;
import java.security.PrivateKey;
import java.util.Base64;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test case for the TLS reconciliation of {@link IngressReconciler}.
 */
class IngressReconcilerTlsTest {

    private static final String NAMESPACE = "tls-review-ns";

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    private static final String ROTATED_CERTIFICATE_CHAIN = "/ssl/rotated-cert.pem";

    private static final String ROTATED_PRIVATE_KEY = "/ssl/rotated-key.pem";

    private static final String DIVIDE = PluginEnum.DIVIDE.getName();

    @AfterEach
    void cleanUp() {
        for (String name : List.of("keep-ingress", "multi-ingress", "invalid-ingress", "valid-ingress", "deleted-ingress",
                "retain-ingress", "retain-delete-ingress", "never-counted-ingress", "owner-ingress", "survivor-ingress",
                "default-host-ingress", "manual-host-ingress", "rotate-ingress", "end-to-end-rotate-ingress",
                "same-revision-ingress", "takeover-owner-ingress", "takeover-survivor-ingress")) {
            IngressCache.getInstance().remove(NAMESPACE, name);
            IngressSecretCache.getInstance().removeDomainByIngress(NAMESPACE, name);
            IngressSelectorCache.getInstance().remove(NAMESPACE, name, DIVIDE);
        }
        IngressSecretCache.getInstance().releaseDomain("handoff.example.com", NAMESPACE, "survivor-ingress");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "survivor-ingress", "handoff.example.com");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "rotate-ingress", "rotate.example.com");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "end-to-end-rotate-ingress", "end-to-end.example.com");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "same-revision-ingress", "same-revision.example.com");
        IngressSecretCache.getInstance().releaseDomain("takeover.example.com", NAMESPACE, "takeover-survivor-ingress");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "takeover-owner-ingress", "takeover.example.com");
        IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, "takeover-survivor-ingress", "takeover.example.com");
    }

    @Test
    void shouldKeepTheProviderWhenTheSecretCannotBeRead() throws IOException {
        String domain = "keep.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        SslProvider provider = mock(SslProvider.class);
        mapping.addSslProvider(domain, provider);
        IngressSecretCache.getInstance().putDomainByIngress(NAMESPACE, "keep-ingress", Set.of(domain));
        IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);

        // The parser returns an empty TLS list when reading the Secret fails, but the spec still declares the host.
        V1Ingress ingress = tlsIngress("keep-ingress", domain, "tls-missing");
        reconciler(ingress, parser(List.of(configWithoutTls())), mapping)
                .reconcile(new Request(NAMESPACE, "keep-ingress"));

        assertSame(provider, resolve(mapping, domain));
        assertTrue(IngressSecretCache.getInstance().getDomainByIngress(NAMESPACE, "keep-ingress").contains(domain));
    }

    @Test
    void shouldKeepTheProviderWhenASiblingConfigurationCarriesNoTls() throws IOException {
        String domain = "multi.example.com";
        V1Ingress ingress = tlsIngress("multi-ingress", domain, "tls-multi");
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        List<ShenyuMemoryConfig> configs = List.of(
                configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)),
                configWithoutTls());

        reconciler(ingress, parser(configs), mapping, catalog).reconcile(new Request(NAMESPACE, "multi-ingress"));

        assertNotNull(resolve(mapping, domain));
        assertTrue(catalog.snapshot(domain).isPresent());
    }

    @Test
    void shouldLetAValidIngressClaimADomainAfterAnInvalidOne() throws IOException {
        String domain = "claim.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        V1Ingress invalid = tlsIngress("invalid-ingress", domain, "tls-invalid");
        V1Ingress valid = tlsIngress("valid-ingress", domain, "tls-valid");
        List<ShenyuMemoryConfig> invalidConfigs = List.of(
                configWithTls(domain, resource(CERTIFICATE_CHAIN), mismatchKey()));
        List<ShenyuMemoryConfig> validConfigs = List.of(
                configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)));

        reconciler(invalid, parser(invalidConfigs), mapping, catalog).reconcile(new Request(NAMESPACE, "invalid-ingress"));
        reconciler(valid, parser(validConfigs), mapping, catalog).reconcile(new Request(NAMESPACE, "valid-ingress"));

        assertNotNull(resolve(mapping, domain));
    }

    @Test
    void shouldClearTheTlsMarkerWhenTheIngressIsDeleted() {
        IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, "deleted-ingress");

        reconciler(null, parser(Collections.emptyList()), new ShenyuSniAsyncMapping())
                .reconcile(new Request(NAMESPACE, "deleted-ingress"));

        assertFalse(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, "deleted-ingress"));
    }

    @Test
    void shouldCleanUpWhenTheFirstReconcileCouldNotReadTheSecret() {
        String name = "never-counted-ingress";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress declared = tlsIngress(name, "never.example.com", "tls-missing");
        reconciler(declared, parser(List.of(configWithoutTls())), mapping).reconcile(new Request(NAMESPACE, name));

        V1Ingress removed = plainIngress(name);
        assertDoesNotThrow(() -> reconciler(removed, parser(List.of(configWithoutTls())), mapping)
                .reconcile(new Request(NAMESPACE, name)));
    }

    @Test
    void shouldRemoveTlsWithoutExceptionWhenTheDomainWasRetainedThroughAnUnreadableSecret() throws IOException {
        String name = "retain-ingress";
        String domain = "retain.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress declared = tlsIngress(name, domain, "tls-retain");
        reconciler(declared, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));
        assertNotNull(resolve(mapping, domain));

        // The Secret becomes unreadable while the Ingress still declares the host.
        IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, name);
        reconciler(declared, parser(List.of(configWithoutTls())), mapping).reconcile(new Request(NAMESPACE, name));
        assertNotNull(resolve(mapping, domain));

        // Removing the TLS block must decrement the retained domain instead of throwing.
        V1Ingress removed = plainIngress(name);
        assertDoesNotThrow(() -> reconciler(removed, parser(List.of(configWithoutTls())), mapping)
                .reconcile(new Request(NAMESPACE, name)));
        assertNull(resolve(mapping, domain));
        Set<String> stored = IngressSecretCache.getInstance().getDomainByIngress(NAMESPACE, name);
        assertTrue(Objects.isNull(stored) || !stored.contains(domain));
    }

    @Test
    void shouldDeleteIngressWithoutExceptionWhenTheDomainWasRetainedThroughAnUnreadableSecret() throws IOException {
        String name = "retain-delete-ingress";
        String domain = "retain-delete.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress declared = tlsIngress(name, domain, "tls-retain-delete");
        reconciler(declared, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));
        IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, name);
        reconciler(declared, parser(List.of(configWithoutTls())), mapping).reconcile(new Request(NAMESPACE, name));
        assertNotNull(resolve(mapping, domain));

        // Deleting the Ingress must decrement the retained domain instead of throwing.
        assertDoesNotThrow(() -> reconciler(null, parser(Collections.emptyList()), mapping)
                .reconcile(new Request(NAMESPACE, name)));
        assertNull(resolve(mapping, domain));
        assertNull(IngressSecretCache.getInstance().getDomainByIngress(NAMESPACE, name));
    }

    @Test
    void shouldLetTheSurvivingDeclarerTakeOverWhenTheOwnerIsDeleted() throws IOException {
        String domain = "handoff.example.com";
        String ownerName = "owner-ingress";
        final String survivorName = "survivor-ingress";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        final TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        SslProvider ownerProvider = mock(SslProvider.class);
        mapping.addSslProvider(domain, ownerProvider);
        IngressCache.getInstance().put(NAMESPACE, ownerName, tlsIngress(ownerName, domain, "tls-owner"));
        IngressSecretCache.getInstance().claimDomain(domain, NAMESPACE, ownerName);
        IngressSecretCache.getInstance().putDomainByIngress(NAMESPACE, ownerName, Set.of(domain));
        IngressSecretCache.getInstance().putDomainByIngress(NAMESPACE, survivorName, Set.of(domain));
        IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);
        IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);
        V1Ingress survivor = tlsIngress(survivorName, domain, "tls-survivor");

        reconciler(null, parser(Collections.emptyList()),
                new TlsSecretTargets(mapping, catalog, null, null, false),
                List.of(survivor), List.of(tlsSecret(NAMESPACE, "tls-survivor")))
                .reconcile(new Request(NAMESPACE, ownerName));

        assertNotNull(resolve(mapping, domain));
        assertNotSame(ownerProvider, resolve(mapping, domain));
        assertTrue(IngressSecretCache.getInstance().isDomainOwner(domain, NAMESPACE, survivorName));
        assertNotNull(IngressSecretCache.getInstance().getTlsRevision(NAMESPACE, survivorName, domain));
        assertEquals("kubernetes-ingress:" + NAMESPACE + "/" + survivorName,
                catalog.snapshot(domain).orElseThrow().sourceId());
    }

    @Test
    void shouldRestoreTheDefaultCertificateWhenTheLastDeclarerIsDeleted() throws IOException {
        String domain = "localhost";
        String name = "default-host-ingress";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        final TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        SslProvider ingressProvider = mock(SslProvider.class);
        mapping.addSslProvider(domain, ingressProvider);
        IngressCache.getInstance().put(NAMESPACE, name, tlsIngress(name, domain, "tls-default-host"));
        IngressSecretCache.getInstance().claimDomain(domain, NAMESPACE, name);
        IngressSecretCache.getInstance().putDomainByIngress(NAMESPACE, name, Set.of(domain));
        IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);

        reconciler(null, parser(Collections.emptyList()),
                new TlsSecretTargets(mapping, catalog, null, null, true),
                Collections.emptyList(), List.of(tlsSecret("default", "default-ingress-crt")))
                .reconcile(new Request(NAMESPACE, name));

        assertNotNull(resolve(mapping, domain));
        assertNotSame(ingressProvider, resolve(mapping, domain));
        assertEquals(TlsSecretTargets.SECRET_SOURCE_PREFIX + "default/default-ingress-crt",
                catalog.snapshot(domain).orElseThrow().sourceId());
    }

    @Test
    void shouldNotRestoreTheDefaultCertificateInManualMode() throws IOException {
        String domain = "localhost";
        String name = "manual-host-ingress";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        final TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        mapping.addSslProvider(domain, mock(SslProvider.class));
        IngressCache.getInstance().put(NAMESPACE, name, tlsIngress(name, domain, "tls-manual-host"));
        IngressSecretCache.getInstance().claimDomain(domain, NAMESPACE, name);
        IngressSecretCache.getInstance().putDomainByIngress(NAMESPACE, name, Set.of(domain));
        IngressSecretCache.getInstance().getAndIncrementDomainNums(domain);

        reconciler(null, parser(Collections.emptyList()),
                new TlsSecretTargets(mapping, catalog, null, null, false),
                Collections.emptyList(), List.of(tlsSecret("default", "default-ingress-crt")))
                .reconcile(new Request(NAMESPACE, name));

        assertFalse(mapping.map(domain, ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
        assertFalse(catalog.snapshot(domain).isPresent());
    }

    @Test
    void shouldRebuildProviderWhenDirtyMarksAnUnchangedIngress() throws IOException {
        String name = "rotate-ingress";
        String domain = "rotate.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress ingress = tlsIngress(name, domain, "tls-rotate");
        reconciler(ingress, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));
        final SslProvider original = resolve(mapping, domain);
        assertNotNull(original);

        // A Secret change marks the unchanged Ingress dirty; the next reconcile rebuilds the provider.
        IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, name);
        reconciler(ingress, parser(List.of(configWithTls(domain, resource(ROTATED_CERTIFICATE_CHAIN), resource(ROTATED_PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));

        assertNotNull(resolve(mapping, domain));
        assertNotSame(original, resolve(mapping, domain));
        assertFalse(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, name));
    }

    @Test
    void shouldKeepProviderWhenDirtyIngressSeesTheSameRevision() throws IOException {
        String name = "same-revision-ingress";
        String domain = "same-revision.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress ingress = tlsIngress(name, domain, "tls-same-revision");
        List<ShenyuMemoryConfig> configs = List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)));
        reconciler(ingress, parser(configs), mapping).reconcile(new Request(NAMESPACE, name));
        final SslProvider original = resolve(mapping, domain);
        assertNotNull(original);

        IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, name);
        reconciler(ingress, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));

        assertSame(original, resolve(mapping, domain));
        assertFalse(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, name));
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldRotateProviderAfterTheSecretReconcilerMarksTheIngressDirty() throws IOException {
        String name = "end-to-end-rotate-ingress";
        String domain = "end-to-end.example.com";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        V1Ingress ingress = tlsIngress(name, domain, "tls-end-to-end");
        reconciler(ingress, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));
        final SslProvider original = resolve(mapping, domain);

        WorkQueue<Request> workQueue = mock(WorkQueue.class);
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        Indexer<V1Ingress> ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);
        when(ingressIndexer.list()).thenReturn(List.of(ingress));
        SharedIndexInformer<V1Secret> secretInformer = mock(SharedIndexInformer.class);
        when(secretInformer.getIndexer()).thenReturn(mock(Indexer.class));
        TlsSecretReconciler secretReconciler = new TlsSecretReconciler(ingressInformer, secretInformer, workQueue,
                new TlsSecretTargets(mapping, null, null, null, false));
        secretReconciler.reconcile(new Request(NAMESPACE, "tls-end-to-end"));

        verify(workQueue).add(new Request(NAMESPACE, name));
        assertTrue(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, name));

        reconciler(ingress, parser(List.of(configWithTls(domain, resource(ROTATED_CERTIFICATE_CHAIN), resource(ROTATED_PRIVATE_KEY)))), mapping)
                .reconcile(new Request(NAMESPACE, name));

        assertNotNull(resolve(mapping, domain));
        assertNotSame(original, resolve(mapping, domain));
    }

    @Test
    void shouldHandOffDomainWhenTheOwnerStopsDeclaringIt() throws IOException {
        String domain = "takeover.example.com";
        String ownerName = "takeover-owner-ingress";
        String survivorName = "takeover-survivor-ingress";
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        V1Ingress owner = tlsIngress(ownerName, domain, "tls-takeover-owner");
        V1Ingress survivor = tlsIngress(survivorName, domain, "tls-takeover-survivor");
        reconciler(owner, parser(List.of(configWithTls(domain, resource(CERTIFICATE_CHAIN), resource(PRIVATE_KEY)))),
                mapping, catalog).reconcile(new Request(NAMESPACE, ownerName));
        final SslProvider ownerProvider = resolve(mapping, domain);
        TlsSecretTargets targets = new TlsSecretTargets(mapping, catalog, null, null, false);
        V1Secret survivorSecret = tlsSecret(NAMESPACE, "tls-takeover-survivor", ROTATED_CERTIFICATE_CHAIN, ROTATED_PRIVATE_KEY);
        reconciler(survivor, parser(List.of(configWithTls(domain, resource(ROTATED_CERTIFICATE_CHAIN), resource(ROTATED_PRIVATE_KEY)))),
                targets, List.of(survivor), List.of(survivorSecret)).reconcile(new Request(NAMESPACE, survivorName));

        // The owner drops the TLS block without being deleted; the surviving declarer takes over.
        reconciler(plainIngress(ownerName), parser(List.of(configWithoutTls())),
                targets, List.of(survivor), List.of(survivorSecret)).reconcile(new Request(NAMESPACE, ownerName));

        assertNotNull(resolve(mapping, domain));
        assertNotSame(ownerProvider, resolve(mapping, domain));
        assertTrue(IngressSecretCache.getInstance().isDomainOwner(domain, NAMESPACE, survivorName));
        assertEquals("kubernetes-ingress:" + NAMESPACE + "/" + survivorName,
                catalog.snapshot(domain).orElseThrow().sourceId());
    }

    private static ShenyuMemoryConfig configWithTls(final String domain, final byte[] certificate, final byte[] key) {
        return config(new SslCrtAndKeyStream(domain, new ByteArrayInputStream(certificate), new ByteArrayInputStream(key)));
    }

    private static ShenyuMemoryConfig configWithoutTls() {
        return config(null);
    }

    private static ShenyuMemoryConfig config(final SslCrtAndKeyStream tls) {
        SelectorData selectorData = SelectorData.builder()
                .pluginId(String.valueOf(PluginEnum.DIVIDE.getCode()))
                .pluginName(DIVIDE)
                .name("/tls")
                .build();
        ShenyuMemoryConfig config = new ShenyuMemoryConfig();
        config.setRouteConfigList(List.of(new IngressConfiguration(selectorData, Collections.emptyList(), null)));
        config.setTlsConfigList(Objects.isNull(tls) ? Collections.emptyList() : List.of(tls));
        return config;
    }

    private static IngressParser parser(final List<ShenyuMemoryConfig> configs) {
        IngressParser parser = mock(IngressParser.class);
        when(parser.findPluginDefinition(any())).thenReturn(Optional.empty());
        when(parser.parse(any(), any())).thenReturn(configs);
        return parser;
    }

    private static IngressReconciler reconciler(final V1Ingress ingress, final IngressParser parser,
                                                final ShenyuSniAsyncMapping mapping) {
        return reconciler(ingress, parser, mapping, new TlsCertificateCatalog());
    }

    private static IngressReconciler reconciler(final V1Ingress ingress, final IngressParser parser,
                                                final ShenyuSniAsyncMapping mapping, final TlsCertificateCatalog catalog) {
        return reconciler(ingress, parser, new TlsSecretTargets(mapping, catalog, null, null, false),
                Collections.emptyList(), Collections.emptyList());
    }

    @SuppressWarnings("unchecked")
    private static IngressReconciler reconciler(final V1Ingress ingress, final IngressParser parser,
                                                final TlsSecretTargets targets, final List<V1Ingress> listedIngresses,
                                                final List<V1Secret> secrets) {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        Indexer<V1Ingress> indexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(indexer);
        when(indexer.list()).thenReturn(listedIngresses);
        if (Objects.nonNull(ingress)) {
            when(indexer.getByKey(NAMESPACE + "/" + ingress.getMetadata().getName())).thenReturn(ingress);
        }
        SharedIndexInformer<V1Secret> secretInformer = mock(SharedIndexInformer.class);
        Indexer<V1Secret> secretIndexer = mock(Indexer.class);
        when(secretInformer.getIndexer()).thenReturn(secretIndexer);
        for (V1Secret secret : secrets) {
            when(secretIndexer.getByKey(secret.getMetadata().getNamespace() + "/" + secret.getMetadata().getName()))
                    .thenReturn(secret);
        }
        return new IngressReconciler(ingressInformer, secretInformer, mock(ShenyuCacheRepository.class),
                targets, parser, mock(ApiClient.class));
    }

    private static V1Ingress tlsIngress(final String name, final String domain, final String secretName) {
        Map<String, String> annotations = new HashMap<>();
        annotations.put("kubernetes.io/ingress.class", "shenyu");
        V1IngressTLS tls = new V1IngressTLS();
        tls.setSecretName(secretName);
        tls.setHosts(List.of(domain));
        V1IngressSpec spec = new V1IngressSpec();
        spec.setTls(List.of(tls));
        V1Ingress ingress = new V1IngressBuilder().withNewMetadata().withName(name).withNamespace(NAMESPACE)
                .withAnnotations(annotations).endMetadata().build();
        ingress.setSpec(spec);
        return ingress;
    }

    private static V1Ingress plainIngress(final String name) {
        Map<String, String> annotations = new HashMap<>();
        annotations.put("kubernetes.io/ingress.class", "shenyu");
        V1Ingress ingress = new V1IngressBuilder().withNewMetadata().withName(name).withNamespace(NAMESPACE)
                .withAnnotations(annotations).endMetadata().build();
        ingress.setSpec(new V1IngressSpec());
        return ingress;
    }

    private static V1Secret tlsSecret(final String namespace, final String name) throws IOException {
        return tlsSecret(namespace, name, CERTIFICATE_CHAIN, PRIVATE_KEY);
    }

    private static V1Secret tlsSecret(final String namespace, final String name,
                                      final String certificate, final String key) throws IOException {
        return new V1SecretBuilder().withNewMetadata().withNamespace(namespace).withName(name).endMetadata()
                .withData(Map.of(TlsSecretTargets.TLS_CERTIFICATE_KEY, resource(certificate),
                        TlsSecretTargets.TLS_PRIVATE_KEY_KEY, resource(key)))
                .build();
    }

    private static SslProvider resolve(final ShenyuSniAsyncMapping mapping, final String domain) {
        Promise<SslProvider> promise = ImmediateEventExecutor.INSTANCE.newPromise();
        return mapping.map(domain, promise).getNow();
    }

    private static byte[] resource(final String path) throws IOException {
        try (InputStream input = IngressReconcilerTlsTest.class.getResourceAsStream(path)) {
            assertNotNull(input, "Missing test resource " + path);
            return input.readAllBytes();
        }
    }

    private static byte[] mismatchKey() {
        try {
            KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
            generator.initialize(2048);
            PrivateKey privateKey = generator.generateKeyPair().getPrivate();
            String body = Base64.getMimeEncoder(64, new byte[]{'\n'}).encodeToString(privateKey.getEncoded());
            return ("-----BEGIN PRIVATE KEY-----\n" + body + "\n-----END PRIVATE KEY-----\n").getBytes(StandardCharsets.US_ASCII);
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }
}
