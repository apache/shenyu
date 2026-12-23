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
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressSpec;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1SecretBuilder;
import io.netty.util.concurrent.ImmediateEventExecutor;
import io.netty.util.concurrent.Promise;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.k8s.cache.IngressSecretCache;
import org.junit.jupiter.api.Test;
import reactor.netty.tcp.SslProvider;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.security.KeyPairGenerator;
import java.security.NoSuchAlgorithmException;
import java.security.PrivateKey;
import java.time.Instant;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link TlsSecretReconciler}.
 */
class TlsSecretReconcilerTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    private static final String DEFAULT_NAMESPACE = "shenyu-ingress";

    private static final String DEFAULT_NAME = "default-cert";

    private static final String DEFAULT_SOURCE = TlsSecretTargets.SECRET_SOURCE_PREFIX + DEFAULT_NAMESPACE + "/" + DEFAULT_NAME;

    @Test
    @SuppressWarnings("unchecked")
    void shouldQueueIngressesThatReferenceTheSecret() {
        WorkQueue<Request> workQueue = mock(WorkQueue.class);
        V1Ingress ingress = ingress("ns-a", "ingress-a", "tls-a");
        V1Ingress other = ingress("ns-b", "ingress-b", "tls-a");
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of(ingress, other)),
                secretInformer(null), workQueue, new TlsSecretTargets(new ShenyuSniAsyncMapping(), null, null, null, false));

        reconciler.reconcile(new Request("ns-a", "tls-a"));

        verify(workQueue).add(new Request("ns-a", "ingress-a"));
        verify(workQueue, never()).add(new Request("ns-b", "ingress-b"));
        assertTrue(IngressSecretCache.getInstance().consumeTlsDirty("ns-a", "ingress-a"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldIgnoreUnrelatedSecrets() {
        WorkQueue<Request> workQueue = mock(WorkQueue.class);
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of(ingress("ns-a", "ingress-a", "tls-a"))),
                secretInformer(null), workQueue, new TlsSecretTargets(new ShenyuSniAsyncMapping(), null, null, null, false));

        reconciler.reconcile(new Request("ns-a", "other-secret"));

        verify(workQueue, never()).add(any(Request.class));
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldDoNothingWhenSniIsDisabled() {
        WorkQueue<Request> workQueue = mock(WorkQueue.class);
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of(ingress("ns-a", "ingress-a", "tls-a"))),
                secretInformer(null), workQueue, new TlsSecretTargets(null, null, null, null, false));

        reconciler.reconcile(new Request("ns-a", "tls-a"));

        verifyNoInteractions(workQueue);
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldApplyTheRotatedDefaultSecretAndDropStaleHosts() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(snapshot("old.example.com"));
        IngressSecretCache.getInstance().putDefaultSecretHosts(DEFAULT_SOURCE, Set.of("old.example.com"));
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of()),
                secretInformer(defaultSecret()), mock(WorkQueue.class),
                new TlsSecretTargets(mapping, catalog, DEFAULT_NAMESPACE, DEFAULT_NAME, true));

        reconciler.reconcile(new Request(DEFAULT_NAMESPACE, DEFAULT_NAME));

        assertNotNull(resolve(mapping, "localhost"));
        assertTrue(catalog.snapshot("localhost").isPresent());
        assertFalse(catalog.snapshot("old.example.com").isPresent());
        assertFalse(mapping.map("old.example.com", ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
        assertTrue(IngressSecretCache.getInstance().getDefaultSecretHosts(DEFAULT_SOURCE).contains("localhost"));
        assertFalse(IngressSecretCache.getInstance().getDefaultSecretHosts(DEFAULT_SOURCE).contains("old.example.com"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldDropStaleDefaultHostsWithoutCatalog() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        mapping.addSslProvider("old.example.com", mock(SslProvider.class));
        IngressSecretCache.getInstance().putDefaultSecretHosts(DEFAULT_SOURCE, Set.of("old.example.com"));
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of()),
                secretInformer(defaultSecret()), mock(WorkQueue.class),
                new TlsSecretTargets(mapping, null, DEFAULT_NAMESPACE, DEFAULT_NAME, true));

        reconciler.reconcile(new Request(DEFAULT_NAMESPACE, DEFAULT_NAME));

        assertNotNull(resolve(mapping, "localhost"));
        assertFalse(mapping.map("old.example.com", ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldNotApplyTheDefaultSecretInManualMode() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of()),
                secretInformer(defaultSecret()), mock(WorkQueue.class),
                new TlsSecretTargets(mapping, catalog, DEFAULT_NAMESPACE, DEFAULT_NAME, false));

        reconciler.reconcile(new Request(DEFAULT_NAMESPACE, DEFAULT_NAME));

        assertFalse(mapping.map("localhost", ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
        assertFalse(catalog.snapshot("localhost").isPresent());
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldRecordARejectedDefaultSecretWithoutReplacingHosts() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(snapshot("localhost"));
        IngressSecretCache.getInstance().putDefaultSecretHosts(DEFAULT_SOURCE, Set.of("localhost"));
        V1Secret secret = new V1SecretBuilder().withNewMetadata().withName(DEFAULT_NAME).withNamespace(DEFAULT_NAMESPACE)
                .endMetadata().withData(Map.of("tls.crt", readResource(CERTIFICATE_CHAIN), "tls.key", generateRsaKey())).build();
        TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of()),
                secretInformer(secret), mock(WorkQueue.class),
                new TlsSecretTargets(mapping, catalog, DEFAULT_NAMESPACE, DEFAULT_NAME, true));

        reconciler.reconcile(new Request(DEFAULT_NAMESPACE, DEFAULT_NAME));

        assertNotNull(catalog.snapshot("localhost").orElseThrow().lastFailure());
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldNotOverwriteAnIngressOwnedHostWhenRotatingTheDefaultSecret() throws IOException {
        ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        SslProvider ingressProvider = mock(SslProvider.class);
        mapping.addSslProvider("localhost", ingressProvider);
        IngressSecretCache.getInstance().putDefaultSecretHosts(DEFAULT_SOURCE, Set.of());
        assertTrue(IngressSecretCache.getInstance().claimDomain("localhost", "owner-ns", "owner-ingress"));
        try {
            TlsSecretReconciler reconciler = new TlsSecretReconciler(ingressInformer(List.of()),
                    secretInformer(defaultSecret()), mock(WorkQueue.class),
                    new TlsSecretTargets(mapping, catalog, DEFAULT_NAMESPACE, DEFAULT_NAME, true));

            reconciler.reconcile(new Request(DEFAULT_NAMESPACE, DEFAULT_NAME));

            assertSame(ingressProvider, resolve(mapping, "localhost"));
            assertFalse(catalog.snapshot("localhost").isPresent());
        } finally {
            IngressSecretCache.getInstance().releaseDomain("localhost", "owner-ns", "owner-ingress");
        }
    }

    @Test
    void shouldRecognizeASecretWithCertificateAndKey() throws IOException {
        assertTrue(TlsSecretReconciler.isTlsSecret(defaultSecret()));
    }

    @Test
    void shouldCompareSecretDataByContent() {
        V1Secret first = new V1SecretBuilder().withData(Map.of("tls.crt", new byte[]{1, 2})).build();
        V1Secret same = new V1SecretBuilder().withData(Map.of("tls.crt", new byte[]{1, 2})).build();
        V1Secret changed = new V1SecretBuilder().withData(Map.of("tls.crt", new byte[]{1, 3})).build();

        assertTrue(TlsSecretReconciler.sameData(first, same));
        assertFalse(TlsSecretReconciler.sameData(first, changed));
    }

    private static V1Secret defaultSecret() throws IOException {
        return new V1SecretBuilder().withNewMetadata().withName(DEFAULT_NAME).withNamespace(DEFAULT_NAMESPACE)
                .endMetadata().withData(Map.of("tls.crt", readResource(CERTIFICATE_CHAIN), "tls.key", readResource(PRIVATE_KEY)))
                .build();
    }

    private static CertificateSnapshot snapshot(final String domain) {
        return new CertificateSnapshot(domain, "CN=" + domain, "CN=" + domain, Instant.now().minusSeconds(60),
                Instant.now().plusSeconds(3600), DEFAULT_SOURCE, "previous", Instant.now(), null);
    }

    private static V1Ingress ingress(final String namespace, final String name, final String secretName) {
        V1Ingress ingress = new V1IngressBuilder().withNewMetadata().withName(name).withNamespace(namespace).endMetadata().build();
        V1IngressTLS tls = new V1IngressTLS();
        tls.setSecretName(secretName);
        V1IngressSpec spec = new V1IngressSpec();
        spec.setTls(List.of(tls));
        ingress.setSpec(spec);
        return ingress;
    }

    private static SslProvider resolve(final ShenyuSniAsyncMapping mapping, final String domain) {
        Promise<SslProvider> promise = ImmediateEventExecutor.INSTANCE.newPromise();
        return mapping.map(domain, promise).getNow();
    }

    @SuppressWarnings("unchecked")
    private static SharedIndexInformer<V1Ingress> ingressInformer(final List<V1Ingress> ingresses) {
        SharedIndexInformer<V1Ingress> informer = mock(SharedIndexInformer.class);
        Indexer<V1Ingress> indexer = mock(Indexer.class);
        when(informer.getIndexer()).thenReturn(indexer);
        when(indexer.list()).thenReturn(ingresses);
        return informer;
    }

    @SuppressWarnings("unchecked")
    private static SharedIndexInformer<V1Secret> secretInformer(final V1Secret secret) {
        SharedIndexInformer<V1Secret> informer = mock(SharedIndexInformer.class);
        Indexer<V1Secret> indexer = mock(Indexer.class);
        when(informer.getIndexer()).thenReturn(indexer);
        when(indexer.getByKey(DEFAULT_NAMESPACE + "/" + DEFAULT_NAME)).thenReturn(secret);
        return informer;
    }

    private static byte[] readResource(final String path) throws IOException {
        try (InputStream input = TlsSecretReconcilerTest.class.getResourceAsStream(path)) {
            assertNotNull(input, "Missing test resource " + path);
            return input.readAllBytes();
        }
    }

    private static byte[] generateRsaKey() {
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
