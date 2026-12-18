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

package org.apache.shenyu.common.ai.prompt;

import java.nio.charset.StandardCharsets;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/** Complete, bounded namespace snapshot published as one unit with a monotonic generation. */
public record PromptReleaseSnapshot(String namespaceId, long generation, List<Release> releases, boolean transportSuspended) {

    public static final int BUCKETS = 10000;

    public static final int MAX_BYTES = 262144;

    private static final int MAX_ALIASES = 64;

    private static final int HASH_PREFIX = 8;

    private static final int HEX_RADIX = 16;

    public PromptReleaseSnapshot(final String namespaceId, final long generation, final List<Release> releases) {
        this(namespaceId, generation, releases, false);
    }

    public PromptReleaseSnapshot {
        PromptManifest.identifier(namespaceId);
        PromptManifest.require(generation > 0 && releases.size() <= MAX_ALIASES);
        PromptManifest.require(!transportSuspended || releases.isEmpty());
        releases = List.copyOf(releases);
        Set<String> seen = new HashSet<>();
        for (Release release : releases) {
            PromptManifest.Identity id = release.stable().identity();
            PromptManifest.require(id.namespaceId().equals(namespaceId) && release.generation() <= generation);
            PromptManifest.require(seen.add(id.tenant() + "|" + id.promptId()));
        }
    }

    /**
     * Keep the release generation visible while withholding manifests on an unconfirmed transport.
     * @param namespace owning namespace
     * @param generation last committed namespace generation
     * @return projection carrying no prompt content
     */
    public static PromptReleaseSnapshot suspended(final String namespace, final long generation) {
        return new PromptReleaseSnapshot(namespace, generation, List.of(), true);
    }

    /** Find the authoritative release within the authenticated tenant. */
    public Release find(final String tenant, final String alias) {
        return releases.stream().filter(release -> matches(release, tenant, alias)).findFirst().orElse(null);
    }

    /** Match a release by trusted tenant and local alias. */
    public static boolean matches(final Release release, final String tenant, final String alias) {
        PromptManifest.Identity id = release.stable().identity();
        return id.tenant().equals(tenant) && id.promptId().equals(alias);
    }

    /** Reject a snapshot larger than the transport contract before parsing it. */
    public static void checkSize(final String wire) {
        PromptManifest.require(wire.length() <= MAX_BYTES && wire.getBytes(StandardCharsets.UTF_8).length <= MAX_BYTES);
    }

    /** One tenant's stable alias with an optional active canary. */
    public record Release(PromptManifest stable, PromptManifest candidate, int basisPoints, long startedAt, long generation) {

        public Release {
            Objects.requireNonNull(stable);
            PromptManifest.require(generation > 0 && startedAt > 0);
            if (Objects.isNull(candidate)) {
                PromptManifest.require(basisPoints == 0);
            } else {
                PromptManifest.require(sameAlias(stable.identity(), candidate.identity()));
                PromptManifest.require(!stable.identity().promptVersion().equals(candidate.identity().promptVersion()));
                PromptManifest.require(basisPoints > 0 && basisPoints < BUCKETS);
            }
        }

        /** Select deterministically for an authenticated subject within this tenant and alias. */
        public PromptManifest select(final String subject) {
            if (Objects.isNull(candidate)) {
                return stable;
            }
            PromptManifest.Identity id = stable.identity();
            String hash = PromptManifest.sha256(String.join("|", id.namespaceId(), id.tenant(), id.promptId(), subject));
            long bucket = Long.parseUnsignedLong(hash.substring(0, HASH_PREFIX), HEX_RADIX) % BUCKETS;
            return bucket < basisPoints ? candidate : stable;
        }

        private static boolean sameAlias(final PromptManifest.Identity first, final PromptManifest.Identity second) {
            return first.namespaceId().equals(second.namespaceId()) && first.tenant().equals(second.tenant()) && first.promptId().equals(second.promptId());
        }
    }

}
