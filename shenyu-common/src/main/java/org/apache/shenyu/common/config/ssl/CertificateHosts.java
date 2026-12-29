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

package org.apache.shenyu.common.config.ssl;

import javax.naming.InvalidNameException;
import javax.naming.ldap.LdapName;
import javax.naming.ldap.Rdn;
import java.security.cert.CertificateParsingException;
import java.security.cert.X509Certificate;
import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Derives the host names a certificate can serve from its subject alternative names and CN.
 *
 * <p>Only DNS names are returned. A certificate without subject alternative names falls back to its
 * subject common names, which mirrors how browsers treat legacy certificates.</p>
 */
public final class CertificateHosts {

    private static final int DNS_NAME_TYPE = 2;

    private static final String SINGLE_LABEL = "[^.]+";

    private CertificateHosts() {
    }

    /**
     * Get the DNS host names of a certificate.
     *
     * @param certificate the leaf certificate
     * @return the host names, empty when the certificate has none
     */
    public static Set<String> of(final X509Certificate certificate) {
        Set<String> hosts = new LinkedHashSet<>();
        try {
            Collection<List<?>> alternativeNames = certificate.getSubjectAlternativeNames();
            if (Objects.nonNull(alternativeNames)) {
                for (List<?> alternativeName : alternativeNames) {
                    if (alternativeName.size() >= 2 && Integer.valueOf(DNS_NAME_TYPE).equals(alternativeName.get(0))) {
                        hosts.add(String.valueOf(alternativeName.get(1)));
                    }
                }
            }
        } catch (CertificateParsingException e) {
            hosts.clear();
        }
        if (hosts.isEmpty()) {
            hosts.addAll(subjectCommonNames(certificate));
        }
        return Set.copyOf(hosts);
    }

    /**
     * Whether any of the certificate host names covers the requested domain.
     *
     * <p>Wildcards follow the SNI matcher: a wildcard covers one DNS label, so {@code *.example.com}
     * covers {@code api.example.com} but not {@code a.b.example.com}. Matching is case-insensitive.</p>
     *
     * @param hosts the host names a certificate can serve
     * @param domain the requested domain
     * @return true when a certificate host name covers the domain
     */
    public static boolean matches(final Set<String> hosts, final String domain) {
        return hosts.stream().anyMatch(host -> matches(host, domain));
    }

    /**
     * Whether one certificate host name covers the requested domain.
     *
     * @param host the certificate host name, which may contain a wildcard
     * @param domain the requested domain
     * @return true when the host name covers the domain
     */
    public static boolean matches(final String host, final String domain) {
        return compile(host).matcher(domain).matches();
    }

    /**
     * Compile one certificate host name into a case-insensitive pattern.
     *
     * <p>Every character except {@code *} is matched literally, so host names containing regex
     * metacharacters cannot change the match or fail to compile. A {@code *} covers one DNS
     * label.</p>
     *
     * @param host the certificate host name, which may contain a wildcard
     * @return the compiled pattern
     */
    public static Pattern compile(final String host) {
        String[] segments = host.split("\\*", -1);
        StringBuilder regex = new StringBuilder();
        for (int i = 0; i < segments.length; i++) {
            if (i > 0) {
                regex.append(SINGLE_LABEL);
            }
            if (!segments[i].isEmpty()) {
                regex.append(Pattern.quote(segments[i]));
            }
        }
        return Pattern.compile(regex.toString(), Pattern.CASE_INSENSITIVE);
    }

    private static List<String> subjectCommonNames(final X509Certificate certificate) {
        try {
            LdapName name = new LdapName(certificate.getSubjectX500Principal().getName());
            List<String> commonNames = new ArrayList<>();
            for (Rdn rdn : name.getRdns()) {
                if ("CN".equalsIgnoreCase(rdn.getType())) {
                    commonNames.add(String.valueOf(rdn.getValue()));
                }
            }
            return commonNames;
        } catch (InvalidNameException e) {
            return List.of();
        }
    }
}
