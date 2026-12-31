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

package org.apache.shenyu.admin.listener.websocket;

import com.github.benmanes.caffeine.cache.Cache;
import com.github.benmanes.caffeine.cache.Caffeine;
import jakarta.websocket.Session;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;

import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

/**
 * Bounded, Admin-local view of the latest tracked Divide rule update per namespace.
 */
public final class RuleApplicationTracker {

    private static final int MAX_NAMESPACES = 128;

    private static final int MAX_GATEWAYS = 256;

    private static final Duration RETENTION = Duration.ofMinutes(5);

    private final Cache<String, Update> updates = Caffeine.newBuilder()
            .maximumSize(MAX_NAMESPACES).expireAfterWrite(RETENTION).build();

    private final Cache<DisconnectedGateway, GatewayStatus> disconnected = Caffeine.newBuilder()
            .maximumSize(MAX_GATEWAYS).expireAfterWrite(RETENTION).build();

    String begin(final String namespace, final String ruleId, final List<Gateway> recipients) {
        Map<String, Target> targets = new LinkedHashMap<>();
        for (Gateway gateway : recipients) {
            if (targets.size() >= MAX_GATEWAYS) {
                break;
            }
            targets.putIfAbsent(gateway.address(), new Target(gateway.session(), gateway.bootId(),
                    Objects.isNull(gateway.bootId()) ? State.UNSUPPORTED : State.PENDING));
        }
        for (Map.Entry<DisconnectedGateway, GatewayStatus> entry : disconnected.asMap().entrySet()) {
            if (targets.size() >= MAX_GATEWAYS) {
                break;
            }
            if (namespace.equals(entry.getKey().namespace())) {
                GatewayStatus status = entry.getValue();
                targets.putIfAbsent(status.address(), new Target(null, status.bootId(), State.UNKNOWN));
            }
        }
        String updateId = UUID.randomUUID().toString();
        updates.put(namespace, new Update(updateId, ruleId, targets));
        return updateId;
    }

    void disconnected(final String namespace, final Gateway gateway) {
        disconnected.put(new DisconnectedGateway(namespace, gateway.address()),
                new GatewayStatus(gateway.address(), gateway.bootId(), State.UNKNOWN));
    }

    void acknowledge(final String namespace, final Session session, final WebsocketRuleAcknowledgement acknowledgement) {
        Update update = updates.getIfPresent(namespace);
        if (Objects.nonNull(update) && update.updateId.equals(acknowledgement.updateId())) {
            update.acknowledge(session, acknowledgement.applied());
        }
    }

    /**
     * Read the most recent update while its observations are retained.
     *
     * @param namespace namespace identifier
     * @return status snapshot, or null if there is no tracked update
     */
    public Snapshot latest(final String namespace) {
        Update update = updates.getIfPresent(namespace);
        return Objects.isNull(update) ? null : update.snapshot();
    }

    /**
     * Result observed for one rule update and gateway session.
     * A FAILED update may already have changed the local rule cache and does not imply rollback.
     * A disconnected session can remain UNKNOWN for this update even after the gateway
     * reconnects and successfully resynchronizes its rules.
     */
    public enum State {
        PENDING, APPLIED, FAILED, UNKNOWN, UNSUPPORTED
    }

    record Gateway(String address, String bootId, Session session) {
    }

    /**
     * One gateway's observation for the update.
     *
     * @param address gateway address
     * @param bootId gateway process identifier, when supported
     * @param state application state
     */
    public record GatewayStatus(String address, String bootId, State state) {
    }

    /**
     * Status of the most recent tracked rule update.
     *
     * @param updateId tracked update identifier
     * @param ruleId rule identifier
     * @param gateways observed gateways
     */
    public record Snapshot(String updateId, String ruleId, List<GatewayStatus> gateways) {
    }

    private record DisconnectedGateway(String namespace, String address) {
    }

    private record Target(Session session, String bootId, State state) {
    }

    private static final class Update {

        private final String updateId;

        private final String ruleId;

        private final Map<String, Target> targets;

        private Update(final String updateId, final String ruleId, final Map<String, Target> targets) {
            this.updateId = updateId;
            this.ruleId = ruleId;
            this.targets = targets;
        }

        private synchronized void acknowledge(final Session session, final boolean applied) {
            if (!session.isOpen()) {
                return;
            }
            targets.replaceAll((address, target) -> target.session() == session && State.PENDING == target.state()
                    ? new Target(session, target.bootId(), applied ? State.APPLIED : State.FAILED) : target);
        }

        private synchronized Snapshot snapshot() {
            return new Snapshot(updateId, ruleId, targets.entrySet().stream().map(entry -> {
                Target target = entry.getValue();
                boolean online = Objects.nonNull(target.session()) && target.session().isOpen();
                return new GatewayStatus(entry.getKey(), target.bootId(), online ? target.state() : State.UNKNOWN);
            }).toList());
        }
    }
}
