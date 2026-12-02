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
import io.kubernetes.client.extended.workqueue.WorkQueue;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressSpec;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Secret;
import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.config.ssl.CertificateActivation;
import org.apache.shenyu.common.config.ssl.CertificateHosts;
import org.apache.shenyu.common.config.ssl.CertificateMaterial;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.CertificateValidationException;
import org.apache.shenyu.common.config.ssl.CertificateValidator;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.apache.shenyu.k8s.cache.IngressSecretCache;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.netty.tcp.SslProvider;

import java.time.Instant;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Reconciles TLS Secret changes that do not modify the owning Ingress.
 *
 * <p>A changed Secret marks every Ingress in its namespace that references it, and queues those
 * Ingresses on the shared ingress work queue so the existing reconcile path re-reads the Secret.
 * The default Secret is also applied to the SNI mapping for the host names of its certificate.
 * The server fallback context used before any SNI lookup keeps the certificate loaded at startup
 * and only changes on restart.</p>
 */
public class TlsSecretReconciler implements Reconciler {

    private static final Logger LOG = LoggerFactory.getLogger(TlsSecretReconciler.class);

    private static final String TLS_CERTIFICATE_KEY = "tls.crt";

    private static final String TLS_PRIVATE_KEY_KEY = "tls.key";

    private static final String DEFAULT_SECRET_NAMESPACE = "default";

    private static final String DEFAULT_SECRET_NAME = "default-ingress-crt";

    private static final String SECRET_SOURCE_PREFIX = "kubernetes-secret:";

    private final SharedIndexInformer<V1Ingress> ingressInformer;

    private final Lister<V1Secret> secretLister;

    private final WorkQueue<Request> ingressWorkQueue;

    private final ShenyuSniAsyncMapping shenyuSniAsyncMapping;

    private final TlsCertificateCatalog certificateCatalog;

    private final String defaultSecretNamespace;

    private final String defaultSecretName;

    /**
     * Instantiates a new TLS secret reconciler.
     *
     * @param ingressInformer the ingress informer
     * @param secretInformer the secret informer
     * @param ingressWorkQueue the shared ingress work queue
     * @param shenyuSniAsyncMapping the gateway SNI mapping, or null when SNI is disabled
     * @param certificateCatalog the active certificate catalog, or null when unavailable
     * @param defaultSecretNamespace the namespace of the default Secret, or null to use the built-in default
     * @param defaultSecretName the name of the default Secret, or null to use the built-in default
     */
    public TlsSecretReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                               final SharedIndexInformer<V1Secret> secretInformer,
                               final WorkQueue<Request> ingressWorkQueue,
                               final ShenyuSniAsyncMapping shenyuSniAsyncMapping,
                               final TlsCertificateCatalog certificateCatalog,
                               final String defaultSecretNamespace,
                               final String defaultSecretName) {
        this.ingressInformer = ingressInformer;
        this.secretLister = new Lister<>(secretInformer.getIndexer());
        this.ingressWorkQueue = ingressWorkQueue;
        this.shenyuSniAsyncMapping = shenyuSniAsyncMapping;
        this.certificateCatalog = certificateCatalog;
        this.defaultSecretNamespace = Objects.isNull(defaultSecretNamespace) ? DEFAULT_SECRET_NAMESPACE : defaultSecretNamespace;
        this.defaultSecretName = Objects.isNull(defaultSecretName) ? DEFAULT_SECRET_NAME : defaultSecretName;
    }

    @Override
    public Result reconcile(final Request request) {
        if (Objects.isNull(shenyuSniAsyncMapping)) {
            // SNI is disabled, so no certificate is served and no Ingress needs a TLS refresh.
            return new Result(false);
        }
        final String namespace = request.getNamespace();
        final String secretName = request.getName();
        final int affected = enqueueAffectedIngresses(namespace, secretName);
        if (isDefaultSecret(namespace, secretName)) {
            applyDefaultSecret(namespace, secretName);
        }
        if (affected > 0) {
            LOG.info("Queue {} ingress(es) after tls secret {}/{} changed", affected, namespace, secretName);
        }
        return new Result(false);
    }

    private int enqueueAffectedIngresses(final String namespace, final String secretName) {
        int affected = 0;
        for (V1Ingress ingress : ingressInformer.getIndexer().list()) {
            V1ObjectMeta metadata = ingress.getMetadata();
            if (Objects.isNull(metadata) || !namespace.equals(metadata.getNamespace())
                    || !referencesSecret(ingress, secretName)) {
                continue;
            }
            IngressSecretCache.getInstance().markTlsDirty(namespace, metadata.getName());
            ingressWorkQueue.add(new Request(namespace, metadata.getName()));
            affected++;
        }
        return affected;
    }

    private void applyDefaultSecret(final String namespace, final String secretName) {
        V1Secret secret = secretLister.namespace(namespace).get(secretName);
        if (Objects.isNull(secret) || MapUtils.isEmpty(secret.getData())) {
            LOG.info("Keep the active default certificate because {}/{} is unavailable", namespace, secretName);
            return;
        }
        byte[] certificateChain = secret.getData().get(TLS_CERTIFICATE_KEY);
        byte[] privateKey = secret.getData().get(TLS_PRIVATE_KEY_KEY);
        if (Objects.isNull(certificateChain) || Objects.isNull(privateKey)) {
            LOG.info("Keep the active default certificate because {}/{} has no tls.crt or tls.key", namespace, secretName);
            return;
        }
        final String sourceId = SECRET_SOURCE_PREFIX + namespace + "/" + secretName;
        try {
            CertificateMaterial material = new CertificateMaterial(secretName, certificateChain, privateKey, sourceId, Instant.now());
            ValidatedCertificate validated = CertificateValidator.validate(material, Instant.now());
            Set<String> hosts = CertificateHosts.of(validated.getChain().get(0));
            Set<String> staleHosts = new HashSet<>(activeDefaultHosts(sourceId));
            staleHosts.removeAll(hosts);
            for (String host : staleHosts) {
                if (IngressSecretCache.getInstance().hasDomainOwner(host)) {
                    // An Ingress still serves this host from its own Secret.
                    continue;
                }
                shenyuSniAsyncMapping.removeSslCertificate(host);
                if (Objects.nonNull(certificateCatalog)) {
                    certificateCatalog.remove(host);
                }
            }
            SslProvider provider = CertificateActivation.toProvider(validated);
            for (String host : hosts) {
                if (IngressSecretCache.getInstance().hasDomainOwner(host)) {
                    // Do not overwrite a provider that an Ingress owns.
                    continue;
                }
                shenyuSniAsyncMapping.addSslProvider(host, provider);
                if (Objects.nonNull(certificateCatalog)) {
                    certificateCatalog.register(CertificateActivation.snapshotFor(host, validated));
                }
            }
            LOG.info("Apply rotated default certificate from {}/{} for {}", namespace, secretName, hosts);
        } catch (CertificateValidationException e) {
            LOG.error("Keep the active default certificate because {}/{} is rejected: {}", namespace, secretName, e.getMessage());
            if (Objects.nonNull(certificateCatalog)) {
                for (String host : activeDefaultHosts(sourceId)) {
                    certificateCatalog.recordFailure(host, e.getMessage());
                }
            }
        }
    }

    private Set<String> activeDefaultHosts(final String sourceId) {
        if (Objects.isNull(certificateCatalog)) {
            return Set.of();
        }
        return certificateCatalog.snapshots().stream()
                .filter(snapshot -> sourceId.equals(snapshot.sourceId()))
                .map(CertificateSnapshot::domain)
                .collect(Collectors.toSet());
    }

    /**
     * Whether a Secret carries a TLS certificate and key pair.
     *
     * @param secret the secret
     * @return true when the secret has tls.crt and tls.key data
     */
    public static boolean isTlsSecret(final V1Secret secret) {
        Map<String, byte[]> data = secret.getData();
        return Objects.nonNull(data) && data.containsKey(TLS_CERTIFICATE_KEY) && data.containsKey(TLS_PRIVATE_KEY_KEY);
    }

    /**
     * Whether two Secrets carry the same data, comparing byte arrays by content.
     *
     * @param oldSecret the previous secret
     * @param newSecret the current secret
     * @return true when the data maps are equal by content
     */
    public static boolean sameData(final V1Secret oldSecret, final V1Secret newSecret) {
        Map<String, byte[]> oldData = oldSecret.getData();
        Map<String, byte[]> newData = newSecret.getData();
        if (Objects.isNull(oldData) || Objects.isNull(newData)) {
            return Objects.isNull(oldData) && Objects.isNull(newData);
        }
        if (!oldData.keySet().equals(newData.keySet())) {
            return false;
        }
        for (Map.Entry<String, byte[]> entry : oldData.entrySet()) {
            if (!Arrays.equals(entry.getValue(), newData.get(entry.getKey()))) {
                return false;
            }
        }
        return true;
    }

    private boolean isDefaultSecret(final String namespace, final String secretName) {
        return defaultSecretNamespace.equals(namespace) && defaultSecretName.equals(secretName);
    }

    private static boolean referencesSecret(final V1Ingress ingress, final String secretName) {
        V1IngressSpec spec = ingress.getSpec();
        if (Objects.isNull(spec) || Objects.isNull(spec.getTls())) {
            return false;
        }
        List<V1IngressTLS> tlsEntries = spec.getTls();
        return tlsEntries.stream().anyMatch(tls -> secretName.equals(tls.getSecretName()));
    }
}
