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

import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;

import java.util.Objects;

/**
 * The certificate targets a Kubernetes Secret change can update.
 *
 * <p>This is the single place that resolves the default Secret identity, the Secret data keys and
 * the source identifier shared by startup activation, Secret rotation and the Ingress reconciler.
 * Keeping them together prevents the join keys used to prune stale hosts from drifting apart.</p>
 *
 * @param shenyuSniAsyncMapping the gateway SNI mapping, or null when SNI is disabled
 * @param certificateCatalog the active certificate catalog, or null when unavailable
 * @param defaultSecretNamespace the default Secret namespace, resolved to the built-in default when null
 * @param defaultSecretName the default Secret name, resolved to the built-in default when null
 * @param k8sCertificateMode whether certificates are managed from Kubernetes Secrets (sni.mod is k8s)
 */
public record TlsSecretTargets(ShenyuSniAsyncMapping shenyuSniAsyncMapping,
                               TlsCertificateCatalog certificateCatalog,
                               String defaultSecretNamespace,
                               String defaultSecretName,
                               boolean k8sCertificateMode) {

    /**
     * The namespace of the built-in default Secret.
     */
    public static final String DEFAULT_SECRET_NAMESPACE = "default";

    /**
     * The name of the built-in default Secret.
     */
    public static final String DEFAULT_SECRET_NAME = "default-ingress-crt";

    /**
     * The Secret data key carrying the certificate chain.
     */
    public static final String TLS_CERTIFICATE_KEY = "tls.crt";

    /**
     * The Secret data key carrying the private key.
     */
    public static final String TLS_PRIVATE_KEY_KEY = "tls.key";

    /**
     * The source identifier prefix of a Secret-backed certificate.
     */
    public static final String SECRET_SOURCE_PREFIX = "kubernetes-secret:";

    /**
     * Resolve the built-in defaults for an absent default Secret configuration.
     *
     * @param shenyuSniAsyncMapping the gateway SNI mapping, or null when SNI is disabled
     * @param certificateCatalog the active certificate catalog, or null when unavailable
     * @param defaultSecretNamespace the configured default Secret namespace, or null
     * @param defaultSecretName the configured default Secret name, or null
     * @param k8sCertificateMode whether certificates are managed from Kubernetes Secrets
     */
    public TlsSecretTargets {
        defaultSecretNamespace = Objects.isNull(defaultSecretNamespace) ? DEFAULT_SECRET_NAMESPACE : defaultSecretNamespace;
        defaultSecretName = Objects.isNull(defaultSecretName) ? DEFAULT_SECRET_NAME : defaultSecretName;
    }

    /**
     * Whether the given Secret is the default certificate Secret.
     *
     * @param namespace the Secret namespace
     * @param name the Secret name
     * @return true when the Secret supplies the default certificate
     */
    public boolean isDefaultSecret(final String namespace, final String name) {
        return defaultSecretNamespace.equals(namespace) && defaultSecretName.equals(name);
    }

    /**
     * The source identifier recorded for certificates read from the default Secret.
     *
     * @return the stable source identifier
     */
    public String secretSourceId() {
        return SECRET_SOURCE_PREFIX + defaultSecretNamespace + "/" + defaultSecretName;
    }
}
