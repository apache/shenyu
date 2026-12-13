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

import org.apache.shenyu.plugin.api.credential.OutboundCredentialProvider;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;

import javax.net.ssl.SSLContext;
import javax.net.ssl.TrustManagerFactory;
import java.io.InputStream;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.KeyStore;
import java.security.cert.CertificateFactory;
import java.time.Duration;

/** Uses the real merged bearer credential SPI and request-owned lease for an HTTPS exchange. */
public final class WorkloadCredentialProbe {
    private static final URI UPSTREAM = URI.create("https://orders.shenyu-8074.svc:8443/invoke/fixture-orders:read");
    private static final URI PROVIDER = URI.create("https://issuer.shenyu-8074.svc:8443/exchange/fixture-orders:read");
    private static final Path PROJECTION = Path.of("/var/run/shenyu-identity/workload");
    private static final Duration TIMEOUT = Duration.ofSeconds(3);

    private WorkloadCredentialProbe() { }

    private static OutboundCredentialTarget binding(final String version) {
        // The merged managed MCP bearer capability uses an empty legacy namespace in its binding.
        // The independent broker verifies Kubernetes namespace, ServiceAccount UID, issuer and audience.
        return new OutboundCredentialTarget(OutboundCredentialTarget.Capability.MCP_BEARER, "",
                "fixture-gateway", UPSTREAM, "external-provider", version);
    }

    private static HttpClient client() throws Exception {
        final KeyStore store = KeyStore.getInstance(KeyStore.getDefaultType());
        store.load(null, null);
        try (InputStream ca = Files.newInputStream(Path.of("/var/run/fixture-ca/ca.crt"))) {
            store.setCertificateEntry("fixture", CertificateFactory.getInstance("X.509").generateCertificate(ca));
        }
        final TrustManagerFactory trust = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm());
        trust.init(store);
        final SSLContext context = SSLContext.getInstance("TLS");
        context.init(null, trust.getTrustManagers(), null);
        return HttpClient.newBuilder().sslContext(context).connectTimeout(TIMEOUT)
                .followRedirects(HttpClient.Redirect.NEVER).build();
    }

    private static HttpResponse<String> post(final HttpClient http, final URI endpoint, final String bearer) {
        final HttpRequest request = HttpRequest.newBuilder(endpoint).timeout(TIMEOUT)
                .header("Authorization", "Bearer " + bearer).POST(HttpRequest.BodyPublishers.noBody()).build();
        try {
            return http.send(request, HttpResponse.BodyHandlers.ofString());
        } catch (Exception error) {
            throw new IllegalStateException("fixture transport unavailable");
        }
    }

    private static OutboundCredentialProvider provider(final OutboundCredentialTarget configured, final HttpClient http) {
        return requested -> {
            if (!configured.equals(requested)) {
                throw new IllegalStateException("unknown credential target");
            }
            try {
                final String projected = Files.readString(PROJECTION).trim();
                final HttpResponse<String> result = post(http, PROVIDER, projected);
                if (result.statusCode() != 200 || !result.body().matches("[A-Za-z0-9_-]{43}")) {
                    throw new IllegalStateException("provider did not issue a lease");
                }
                return new PreparedOutboundCredential(configured, result.body());
            } catch (java.io.IOException error) {
                throw new IllegalStateException("workload identity unavailable");
            }
        };
    }

    private static void mustReject(final Runnable call) {
        try {
            call.run();
        } catch (IllegalStateException expected) {
            return;
        }
        throw new AssertionError("unexpected credential admission");
    }

    public static void main(final String[] args) throws Exception {
        final HttpClient http = client();
        final OutboundCredentialTarget target = binding("generation-1");
        final OutboundCredentialProvider provider = provider(target, http);
        mustReject(() -> provider.prepare(binding("unconfigured")));
        try (PreparedOutboundCredential prepared = provider.prepare(target)) {
            mustReject(() -> prepared.acquire(binding("another-version")));
            try (PreparedOutboundCredential.Lease lease = prepared.acquire(target)) {
                prepared.close();
                mustReject(() -> prepared.acquire(target));
                final int code = lease.apply(value -> post(http, target.endpoint(), value).statusCode());
                if (code != 200) {
                    throw new AssertionError("admitted operation failed");
                }
                lease.close();
                mustReject(() -> lease.apply(value -> value.length()));
            }
        }
        System.out.println("Master OutboundCredentialProvider/target/lease: bound HTTP 200, retired and released admissions denied");
    }
}
