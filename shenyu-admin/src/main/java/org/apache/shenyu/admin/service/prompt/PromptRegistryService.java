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

package org.apache.shenyu.admin.service.prompt;

import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shiro.authz.UnauthorizedException;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.time.Clock;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.UUID;

/**
 * Authenticated registry commands. A database transaction is the publication boundary.
 */
@Service
public class PromptRegistryService {

    private static final String PUBLISHED = "published";

    private static final String DRAFT = "draft";

    private static final String RECEIPT = "receipt";

    private static final String CURRENT = "current";

    private static final String TIP = "tip";

    private static final String VERSION = "version";

    private final PromptRegistryStore store;

    private final PromptRegistryPolicy policies;

    private final NamespaceUserService memberships;

    private final PromptRegistrySync sync;

    private final Clock clock;

    @org.springframework.beans.factory.annotation.Autowired
    public PromptRegistryService(final PromptRegistryStore store, final PromptRegistryPolicy policies,
                                final NamespaceUserService memberships, final PromptRegistrySync sync) {
        this(store, policies, memberships, sync, Clock.systemUTC());
    }

    PromptRegistryService(final PromptRegistryStore store, final PromptRegistryPolicy policies, final NamespaceUserService memberships,
                          final PromptRegistrySync sync, final Clock clock) {
        this.clock = clock;
        this.store = store;
        this.policies = policies;
        this.memberships = memberships;
        this.sync = sync;
    }

    /**
     * Save a mutable draft with optimistic concurrency.
     *
     * @param scope namespace-qualified tenant and prompt
     * @param input mutable content and expected draft generation
     * @return saved draft
     */
    @Transactional
    public PromptRegistryStore.Entry draft(final Scope scope, final Draft input) {
        access(scope, Action.EDIT);
        PromptManifest.require(input.generation() >= 0);
        PromptManifest.Definition content = Objects.requireNonNull(input.definition());
        PromptRegistryStore.Key key = scope.key(DRAFT, CURRENT);
        PromptRegistryStore.Entry prior = store.find(key);
        String owner = Objects.isNull(prior) ? SessionUtil.visitorId() : prior.as(DraftContent.class).owner();
        store.replace(key, input.generation(), new DraftContent(content, owner));
        return store.get(key);
    }

    /**
     * Freeze the precise saved draft into an immutable version.
     *
     * @param scope namespace-qualified tenant and prompt
     * @param input version, source generation and change reason
     * @return immutable manifest
     */
    @Transactional
    public PromptManifest freeze(final Scope scope, final Freeze input) {
        PromptRegistryPolicy.Tenant policy = access(scope, Action.EDIT);
        PromptRegistryStore.Entry draft = store.get(scope.key(DRAFT, CURRENT));
        checkGeneration(draft.generation(), input.draftGeneration());
        DraftContent content = draft.as(DraftContent.class);
        PromptManifest.Creation creation = new PromptManifest.Creation(content.owner(), SessionUtil.visitorId(), clock.millis(), input.reason());
        PromptManifest manifest = PromptManifest.freeze(scope.identity(input.version()), content.definition(), creation);
        policy.inventory().validate(manifest);
        store.insert(scope.key(VERSION, input.version()), 1, manifest);
        return manifest;
    }

    /**
     * Record verified independent evidence without accepting client approval flags.
     *
     * @param scope namespace-qualified tenant and prompt
     * @param evidence signed aggregate measurement
     * @return verified receipt identifier
     */
    @Transactional
    public String submitEvidence(final Scope scope, final PromptEvaluation evidence) {
        PromptRegistryPolicy.Tenant policy = access(scope, Action.EVALUATE);
        String version = evidence.binding().identity().promptVersion();
        PromptManifest manifest = manifest(scope, version);
        PromptReleaseSnapshot.Release canary = null;
        if ("online".equals(evidence.window().stage())) {
            canary = current(scope);
            PromptManifest.require(Objects.nonNull(canary) && manifest.equals(canary.candidate()));
        }
        evidence.verify(policy, manifest, canary, clock.millis());
        String receipt = PromptManifest.sha256(GsonUtils.getGson().toJson(evidence));
        PromptRegistryStore.Key key = scope.key(RECEIPT, receipt);
        if (Objects.isNull(store.find(key))) {
            store.insert(key, 1, evidence);
        }
        return receipt;
    }

    /**
     * Publish, canary, promote, withdraw or roll back a tenant alias.
     *
     * @param scope namespace-qualified tenant and prompt
     * @param command guarded transition and idempotency key
     * @return recorded publication outcome
     */
    @Transactional
    public History release(final Scope scope, final Command command) {
        final PromptRegistryPolicy.Tenant policy = access(scope, Action.RELEASE);
        String actor = SessionUtil.visitorId();
        PromptRegistryStore.Key opKey = scope.key("operation", command.operationId());
        PromptRegistryStore.Entry prior = store.find(opKey);
        if (Objects.nonNull(prior)) {
            History outcome = prior.as(History.class);
            PromptManifest.require(outcome.command().equals(command) && outcome.actor().equals(actor));
            return outcome;
        }
        PromptReleaseSnapshot snapshot = sync.snapshot(scope.namespace());
        PromptReleaseSnapshot.Release before = scope.find(snapshot);
        PromptRegistryStore.Entry tip = store.find(scope.key(TIP, CURRENT));
        checkGeneration(Objects.isNull(tip) ? 0 : tip.as(History.class).generation(), command.expectedGeneration());
        if (command.action() == Operation.PUBLISH && Objects.nonNull(tip)) {
            throw PromptRegistryStore.conflict();
        }
        long generation = Objects.isNull(snapshot) ? 1 : snapshot.generation() + 1;
        long now = clock.millis();
        PromptReleaseSnapshot.Release next = transition(scope, command, before, new Context(policy, generation, now));
        History history = new History(command, actor, now, generation, Objects.isNull(next) ? null : next.stable().identity().promptVersion());
        store.replace(scope.key(TIP, CURRENT), Objects.isNull(tip) ? 0 : tip.generation(), history);
        persist(scope, history, snapshot, next);
        return history;
    }

    private PromptReleaseSnapshot.Release transition(final Scope scope, final Command cmd, final PromptReleaseSnapshot.Release before, final Context context) {
        if (cmd.action() == Operation.WITHDRAW) {
            PromptManifest.require(Objects.nonNull(before));
            return null;
        }
        sync.requireTransport(scope.namespace(), cmd.action() == Operation.ROLLBACK);
        PromptManifest target = manifest(scope, cmd.version());
        context.tenant().inventory().validate(target);
        if (Objects.nonNull(before)) {
            checkCompatibility(before.stable().definition().target(), target.definition().target());
        }
        return switch (cmd.action()) {
            case PUBLISH -> {
                PromptManifest.require(Objects.isNull(before));
                checkReceipt(scope, cmd.offlineReceipt(), target, null, context);
                yield context.stable(target);
            }
            case CANARY -> startCanary(scope, cmd, before, target, context);
            case PROMOTE -> {
                PromptManifest.require(Objects.nonNull(before) && target.equals(before.candidate()));
                checkReceipt(scope, cmd.offlineReceipt(), target, null, context);
                checkReceipt(scope, cmd.onlineReceipt(), target, before, context);
                yield context.stable(target);
            }
            case ROLLBACK -> {
                store.get(scope.key(PUBLISHED, cmd.version()));
                checkReceipt(scope, cmd.offlineReceipt(), target, null, context);
                yield context.stable(target);
            }
            default -> throw new IllegalArgumentException("Unknown prompt release action");
        };
    }

    private static void checkCompatibility(final PromptManifest.Target active, final PromptManifest.Target target) {
        PromptManifest.require(active.taskType().equals(target.taskType()) && active.modelFamily().equals(target.modelFamily()));
        PromptManifest.require(!java.util.Collections.disjoint(active.compatibleModels(), target.compatibleModels()));
    }

    private PromptReleaseSnapshot.Release startCanary(final Scope scope, final Command cmd, final PromptReleaseSnapshot.Release before,
                                                     final PromptManifest target, final Context context) {
        PromptManifest.require(Objects.nonNull(before) && Objects.isNull(before.candidate()));
        context.tenant().inventory().validate(before.stable());
        checkReceipt(scope, cmd.offlineReceipt(), target, null, context);
        int size = cmd.basisPoints();
        PromptManifest.require(size > 0 && size <= context.tenant().evaluation().maxCanaryBasisPoints());
        return new PromptReleaseSnapshot.Release(before.stable(), target, size, context.now(), context.generation());
    }

    private void checkReceipt(final Scope scope, final String id, final PromptManifest target,
                              final PromptReleaseSnapshot.Release canary, final Context context) {
        PromptEvaluation evidence = store.get(scope.key(RECEIPT, PromptManifest.identifier(id))).as(PromptEvaluation.class);
        evidence.verify(context.tenant(), target, canary, context.now());
    }

    private void persist(final Scope scope, final History history, final PromptReleaseSnapshot snapshot, final PromptReleaseSnapshot.Release next) {
        List<PromptReleaseSnapshot.Release> releases = Objects.isNull(snapshot) ? new ArrayList<>() : new ArrayList<>(snapshot.releases());
        releases.removeIf(release -> PromptReleaseSnapshot.matches(release, scope.tenant(), scope.promptId()));
        if (Objects.nonNull(next)) {
            releases.add(next);
            PromptRegistryStore.Key published = scope.key(PUBLISHED, next.stable().identity().promptVersion());
            if (Objects.isNull(store.find(published))) {
                store.insert(published, history.generation(), history);
            }
        }
        PromptReleaseSnapshot updated = new PromptReleaseSnapshot(scope.namespace(), history.generation(), releases);
        sync.save(updated);
        store.insert(scope.key("history", Long.toString(history.generation())), history.generation(), history);
        store.insert(scope.key("operation", history.command().operationId()), history.generation(), history);
        sync.publish(updated);
    }

    /**
     * Read only within the granted tenant; version, draft, history, evidence and release are independently addressable.
     *
     * @param scope namespace-qualified tenant and prompt
     * @param kind registry record kind
     * @param item scoped record identifier
     * @return the authorized record
     */
    public Object read(final Scope scope, final String kind, final String item) {
        access(scope, Action.READ);
        if ("release".equals(kind)) {
            return current(scope);
        }
        PromptManifest.require(List.of(DRAFT, "history", VERSION, RECEIPT, TIP, PUBLISHED).contains(kind));
        return store.get(scope.key(kind, item));
    }

    private PromptReleaseSnapshot.Release current(final Scope scope) {
        return scope.find(sync.snapshot(scope.namespace()));
    }

    private PromptManifest manifest(final Scope scope, final String version) {
        return store.get(scope.key(VERSION, PromptManifest.identifier(version))).as(PromptManifest.class);
    }

    private PromptRegistryPolicy.Tenant access(final Scope scope, final Action action) {
        PromptRegistryPolicy.Tenant tenant = policies.tenant(scope.namespace(), scope.tenant());
        if (SessionUtil.isAdmin()) {
            return tenant;
        }
        String actor = SessionUtil.visitorId();
        List<String> namespaces = memberships.listNamespaceIdByUserId(actor);
        if (Objects.isNull(namespaces) || !namespaces.contains(scope.namespace()) || !action.permits(tenant, actor)) {
            throw new UnauthorizedException("Prompt tenant access denied");
        }
        return tenant;
    }

    private static void checkGeneration(final long actual, final long expected) {
        if (actual != expected) {
            throw PromptRegistryStore.conflict();
        }
    }

    /** Namespace, independently authorized tenant and the production alias (logical prompt ID). */
    public record Scope(String namespace, String tenant, String promptId) {
        public Scope {
            PromptManifest.identifier(namespace);
            PromptManifest.identifier(tenant);
            PromptManifest.identifier(promptId);
        }

        PromptRegistryStore.Key key(final String kind, final String item) {
            return new PromptRegistryStore.Key(kind, namespace, tenant, promptId, PromptManifest.identifier(item));
        }

        PromptManifest.Identity identity(final String version) {
            return new PromptManifest.Identity(namespace, tenant, promptId, version);
        }

        PromptReleaseSnapshot.Release find(final PromptReleaseSnapshot snapshot) {
            return Objects.isNull(snapshot) ? null : snapshot.find(tenant, promptId);
        }
    }

    /** Optimistically edited draft. */
    public record Draft(long generation, PromptManifest.Definition definition) {
    }

    private record DraftContent(PromptManifest.Definition definition, String owner) {
    }

    /** Freeze one exact draft generation. */
    public record Freeze(String version, long draftGeneration, String reason) {
    }

    /** Supported transactional release operations. */
    public enum Operation {
        PUBLISH, CANARY, PROMOTE, ROLLBACK, WITHDRAW
    }

    /** A release target and its trusted evidence references. */
    public record Target(String version, String offlineReceipt, String onlineReceipt, int basisPoints) {
    }

    /** Caller must present the expected alias generation and a fresh operation UUID. */
    public record Command(Operation action, long expectedGeneration, String operationId, String reason, Target target) {
        private static final int MAX_REASON_LENGTH = 256;

        public Command {
            Objects.requireNonNull(action);
            Objects.requireNonNull(target);
            UUID.fromString(operationId);
            PromptManifest.require(Objects.nonNull(reason) && !reason.isBlank() && reason.length() <= MAX_REASON_LENGTH);
        }

        String version() {
            return target.version();
        }

        String offlineReceipt() {
            return target.offlineReceipt();
        }

        String onlineReceipt() {
            return target.onlineReceipt();
        }

        int basisPoints() {
            return target.basisPoints();
        }
    }

    /** Append-only publication actor, reason, generation and outcome. */
    public record History(Command command, String actor, long publishedAt, long generation, String stableVersion) {
    }

    private record Context(PromptRegistryPolicy.Tenant tenant, long generation, long now) {
        PromptReleaseSnapshot.Release stable(final PromptManifest target) {
            return new PromptReleaseSnapshot.Release(target, null, 0, now, generation);
        }
    }

    private enum Action {
        READ, EDIT, EVALUATE, RELEASE;

        boolean permits(final PromptRegistryPolicy.Tenant policy, final String actor) {
            return switch (this) {
                case READ -> policy.editors().contains(actor) || policy.publishers().contains(actor) || policy.evaluators().contains(actor);
                case EDIT -> policy.editors().contains(actor);
                case EVALUATE -> policy.evaluators().contains(actor);
                case RELEASE -> policy.publishers().contains(actor);
            };
        }
    }
}
