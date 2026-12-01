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

import java.time.Instant;

/**
 * Payload-free metadata of one active certificate, safe for diagnostics and metrics.
 *
 * @param domain the host pattern the certificate serves
 * @param subject the distinguished name of the leaf certificate subject
 * @param issuer the distinguished name of the leaf certificate issuer
 * @param notBefore the start of the leaf validity window
 * @param notAfter the end of the leaf validity window
 * @param sourceId the identifier of the source that produced the certificate
 * @param revision the content revision of the source
 * @param loadedAt the instant the certificate was read
 * @param lastFailure a bounded description of the last rejected replacement, or null
 */
public record CertificateSnapshot(String domain, String subject, String issuer, Instant notBefore, Instant notAfter,
                                  String sourceId, String revision, Instant loadedAt, String lastFailure) {

    /**
     * Get the remaining validity in seconds.
     *
     * @param now the reference instant
     * @return seconds until the certificate expires, negative when already expired
     */
    public long secondsToExpiry(final Instant now) {
        return notAfter.getEpochSecond() - now.getEpochSecond();
    }
}
