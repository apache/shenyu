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

package org.apache.shenyu.common.dto;

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.commons.lang3.StringUtils;

import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Complete immutable publication for a namespace. V1 assignments always transport full snapshots.
 */
public final class NamespaceConfigRevision {

    public static final String EVENT_TYPE = "NAMESPACE_CONFIG_REVISION_V1";

    public static final String TARGET_HEADER = "X-Shenyu-Revision-Target-V1";

    public static final int MAX_PAYLOAD_BYTES = 1024 * 1024;

    private static final Pattern TARGET = Pattern.compile("[a-zA-Z0-9][a-zA-Z0-9_.-]{0,63}");

    private final String namespaceId;

    private final long revision;

    private final long baseRevision;

    private final String digest;

    private final String payload;

    /**
     * Restore a publication while preserving the publisher's exact digest.
     * @param namespaceId owning namespace
     * @param revision revision number
     * @param baseRevision publication base
     * @param digest content SHA-256
     * @param payload exact UTF-8 JSON content
     */
    public NamespaceConfigRevision(final String namespaceId, final long revision, final long baseRevision, final String digest, final String payload) {
        this.namespaceId = namespaceId;
        this.revision = revision;
        this.baseRevision = baseRevision;
        this.digest = digest;
        this.payload = payload;
    }

    /**
     * Validate a target identity before it is used as a WebSocket header or assignment key.
     * @param value configured identity
     * @return true for a bounded, nonempty and header-safe identifier
     */
    public static boolean validTarget(final String value) {
        return Objects.nonNull(value) && TARGET.matcher(value).matches();
    }

    /**
     * Validate integrity and the full-snapshot publication lineage before materializing its rows.
     * @param namespace expected namespace
     */
    public void validate(final String namespace) {
        if (StringUtils.isBlank(namespace) || !namespace.equals(namespaceId) || baseRevision < 0 || revision <= baseRevision) {
            throw new IllegalArgumentException("Invalid namespace revision identity or base");
        }
        if (Objects.isNull(payload) || payload.length() > MAX_PAYLOAD_BYTES) {
            throw new IllegalArgumentException("Missing or oversized namespace revision");
        }
        byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
        if (bytes.length > MAX_PAYLOAD_BYTES || !DigestUtils.sha256Hex(bytes).equals(digest)) {
            throw new IllegalArgumentException("Invalid namespace revision content");
        }
    }

    /**
     * Return the owning namespace.
     * @return the owning namespace
     */
    public String getNamespaceId() {
        return namespaceId;
    }

    /**
     * Return the published revision.
     * @return the published revision
     */
    public long getRevision() {
        return revision;
    }

    /**
     * Return the previous published revision.
     * @return the previous published revision
     */
    public long getBaseRevision() {
        return baseRevision;
    }

    /**
     * Return the SHA-256 content digest.
     * @return the SHA-256 content digest
     */
    public String getDigest() {
        return digest;
    }

    /**
     * Return the complete versioned content.
     * @return the complete versioned content
     */
    public String getPayload() {
        return payload;
    }
}
