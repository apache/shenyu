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

package org.apache.shenyu.admin.service.revision;

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.admin.listener.websocket.WebsocketCollector;
import org.apache.shenyu.admin.mapper.NamespaceRevisionMapper;
import org.apache.shenyu.admin.service.NamespaceRevisionAssignmentService;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.RewriteRevisionValidator;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Isolation;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.util.Objects;
import java.util.Optional;

/** Persists explicit publications separately from per-gateway assignments. */
@Service
public class NamespaceRevisionService implements NamespaceRevisionAssignmentService {

    private static final int RETAINED_PUBLICATIONS = 16;

    private static final int MAX_TARGETS = 64;

    private static final String STALE_BASE = "Namespace revision changed; refresh the current base";

    private final NamespaceRevisionMapper revisions;

    private final RewriteRevisionDraft drafts;

    private final RewriteRevisionAccess access;

    private final RewriteRevisionTopology topology;

    public NamespaceRevisionService(final NamespaceRevisionMapper revisions, final RewriteRevisionDraft drafts,
                                    final RewriteRevisionAccess access, final RewriteRevisionTopology topology) {
        this.revisions = revisions;
        this.drafts = drafts;
        this.access = access;
        this.topology = topology;
    }

    @Override
    public boolean isRevisionManaged(final String namespaceId) {
        return Objects.nonNull(revisions.latest(namespaceId));
    }

    @Override
    public Optional<NamespaceConfigRevision> findAssignedRevision(final String namespaceId, final String targetId) {
        return NamespaceConfigRevision.validTarget(targetId) ? Optional.ofNullable(revisions.getAssigned(namespaceId, targetId)) : Optional.empty();
    }

    /**
     * Read the management status of this namespace.
     * @param namespaceId authorized namespace
     * @return publication status without candidate contents
     */
    public Status status(final String namespaceId) {
        access.requireOperator(namespaceId);
        Long latest = revisions.latest(namespaceId);
        return new Status(Objects.nonNull(latest), Objects.requireNonNullElse(latest, 0L));
    }

    /**
     * Enroll one namespace without publishing a candidate or moving an assignment.
     * @param namespaceId authorized namespace
     * @return latest published revision, zero on first enrollment
     */
    @Transactional(propagation = Propagation.REQUIRES_NEW, isolation = Isolation.SERIALIZABLE)
    public long enroll(final String namespaceId) {
        access.requireOperator(namespaceId);
        topology.requireWebsocketOnly();
        if (!namespaceId.equals(revisions.lockNamespace(namespaceId))) {
            throw new IllegalArgumentException("Unknown namespace");
        }
        Long latest = revisions.lockScope(namespaceId);
        if (Objects.nonNull(latest)) {
            return latest;
        }
        access.requireRows(namespaceId, drafts.read(namespaceId));
        revisions.enroll(namespaceId);
        return 0;
    }

    /**
     * Publish one consistent draft or revalidate the content of a retained revision.
     * @param namespaceId authorized namespace
     * @param base expected latest publication
     * @param restore optional revision whose content should be republished
     * @return new publication number
     */
    @Transactional(propagation = Propagation.REQUIRES_NEW, isolation = Isolation.SERIALIZABLE)
    public long publish(final String namespaceId, final long base, final Long restore) {
        access.requireOperator(namespaceId);
        long latest = lockScope(namespaceId);
        if (latest != base) {
            throw new IllegalArgumentException(STALE_BASE);
        }
        if (latest > 0) {
            requireRead(namespaceId, latest);
        }
        String payload = Objects.isNull(restore) ? GsonUtils.getInstance().toJson(drafts.read(namespaceId)) : requireRead(namespaceId, restore).getPayload();
        long next = Math.incrementExact(base);
        NamespaceConfigRevision candidate = new NamespaceConfigRevision(namespaceId, next, base, DigestUtils.sha256Hex(payload), payload);
        access.requireRows(namespaceId, RewriteRevisionValidator.validate(candidate, namespaceId));
        revisions.insertRevision(candidate);
        if (revisions.advance(namespaceId, base, next) != 1) {
            throw new IllegalArgumentException(STALE_BASE);
        }
        revisions.pruneHistory(namespaceId, next - RETAINED_PUBLICATIONS + 1);
        return next;
    }

    /**
     * Advance a gateway's assignment to a positive retained publication.
     * @param namespaceId authorized namespace
     * @param targetId configured gateway identity
     * @param base expected current assignment or zero
     * @param revision requested revision
     * @return effective assignment
     */
    @Transactional(propagation = Propagation.REQUIRES_NEW, isolation = Isolation.SERIALIZABLE)
    public long assign(final String namespaceId, final String targetId, final long base, final long revision) {
        access.requireOperator(namespaceId);
        lockScope(namespaceId);
        if (!NamespaceConfigRevision.validTarget(targetId) || base < 0 || revision <= 0) {
            throw new IllegalArgumentException("Invalid revision assignment");
        }
        long current = Objects.requireNonNullElse(revisions.targetRevision(namespaceId, targetId), 0L);
        requireRead(namespaceId, revision);
        if (current != revision) {
            if (base != current || revision < current) {
                throw new IllegalArgumentException(STALE_BASE);
            }
            changeAssignment(namespaceId, targetId, current, revision);
        }
        notifyAfterCommit(namespaceId);
        return revision;
    }

    private void changeAssignment(final String namespaceId, final String targetId, final long current, final long revision) {
        if (current == 0) {
            if (revisions.targetCount(namespaceId) >= MAX_TARGETS) {
                throw new IllegalStateException("Namespace revision target limit reached");
            }
            revisions.insertTarget(namespaceId, targetId, revision);
            return;
        }
        requireRead(namespaceId, current);
        if (revisions.updateTarget(namespaceId, targetId, current, revision) != 1) {
            throw new IllegalArgumentException(STALE_BASE);
        }
    }

    private long lockScope(final String namespaceId) {
        Long head = revisions.lockScope(namespaceId);
        if (Objects.isNull(head)) {
            throw new IllegalArgumentException("Namespace is not enrolled");
        }
        return head;
    }

    private NamespaceConfigRevision requireRead(final String namespaceId, final long revision) {
        NamespaceConfigRevision stored = revisions.getRevision(namespaceId, revision);
        if (Objects.isNull(stored)) {
            throw new IllegalArgumentException("Unknown or expired namespace revision");
        }
        RewriteRevisionData content = RewriteRevisionValidator.validate(stored, namespaceId);
        access.requireRows(namespaceId, content);
        return stored;
    }

    private void notifyAfterCommit(final String namespaceId) {
        TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {

            @Override
            public void afterCommit() {
                WebsocketCollector.refreshConfigRevision(namespaceId);
            }
        });
    }

    /**
     * Current scope status returned to the dashboard.
     * @param enrolled whether normal writes are drafts
     * @param latestRevision published head
     */
    public record Status(boolean enrolled, long latestRevision) { }
}
