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

import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Immutable subscription-local correlation snapshot shared by AI and MCP.
 * Identity must come from the configured authentication adapter, never wire metadata.
 * Nullable facts are unknown; neither an RPC id nor a trace id is an identity or session.
 * This is diagnostic context, not an authorization grant or a set of metric labels.
 */
public final class AgentRequestContext {

    public static final String REACTOR_KEY = AgentRequestContext.class.getName();

    public static final String EXCHANGE_ATTRIBUTE = REACTOR_KEY;

    /**
     * Exchange attribute marking an internal HTTP tool child invocation dispatched by the agent gateway.
     * Child exchanges own a separate attribute map, so this marker must be visible before any AI plugin runs.
     */
    public static final String HTTP_TOOL_CALL_ATTRIBUTE = REACTOR_KEY + ".HTTP_TOOL_CALL";

    private static final int MAX_REQUEST_ID_LENGTH = 128;

    private static final Pattern REUSABLE_REQUEST_ID =
            Pattern.compile("[A-Za-z0-9._:-]{1," + MAX_REQUEST_ID_LENGTH + "}");

    private final String requestId;

    private final String trafficType;

    private final String selectorId;

    private final String ruleId;

    private final Long configurationVersion;

    private final String tenant;

    private final String subject;

    private final String target;

    private final String operation;

    private final String protocolVersion;

    private final String sessionId;

    private final Attribution attribution;

    public AgentRequestContext(final String requestId, final String trafficType, final String selectorId, final String ruleId) {
        this(requestId, trafficType, selectorId, ruleId, null, null, null, null, null, null, null);
    }

    public AgentRequestContext(final String requestId, final String trafficType, final String selectorId, final String ruleId,
                               final Long configurationVersion, final String tenant, final String subject, final String target,
                               final String operation, final String protocolVersion, final String sessionId) {
        this(requestId, trafficType, selectorId, ruleId, configurationVersion, tenant, subject, target, operation, protocolVersion, sessionId, Attribution.EMPTY);
    }

    private AgentRequestContext(final String requestId, final String trafficType, final String selectorId, final String ruleId,
                                final Long configurationVersion, final String tenant, final String subject, final String target,
                                final String operation, final String protocolVersion, final String sessionId, final Attribution attribution) {
        this.requestId = Objects.requireNonNull(requestId, "requestId");
        this.trafficType = Objects.requireNonNull(trafficType, "trafficType");
        this.selectorId = selectorId;
        this.ruleId = ruleId;
        this.configurationVersion = configurationVersion;
        this.tenant = tenant;
        this.subject = subject;
        this.target = target;
        this.operation = operation;
        this.protocolVersion = protocolVersion;
        this.sessionId = sessionId;
        this.attribution = attribution;
    }

    /**
     * Whether an existing request id is bounded and safe to reuse in response headers and logs.
     *
     * @param requestId candidate request id
     * @return true when the identifier is present and bounded
     */
    public static boolean isReusableRequestId(final String requestId) {
        return Objects.nonNull(requestId) && REUSABLE_REQUEST_ID.matcher(requestId).matches();
    }

    public AgentRequestContext withIdentity(final String trustedTenant, final String trustedSubject) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, configurationVersion, trustedTenant, trustedSubject,
                target, operation, protocolVersion, sessionId, attribution);
    }

    /**
     * Replace only the logical request id while preserving every other fact.
     *
     * @param newRequestId replacement request id
     * @return context copy carrying the replacement id
     */
    public AgentRequestContext withRequestId(final String newRequestId) {
        return new AgentRequestContext(newRequestId, trafficType, selectorId, ruleId, configurationVersion,
                tenant, subject, target, operation, protocolVersion, sessionId, attribution);
    }

    /**
     * Create a copy for the matched observation owner while preserving the logical request id.
     *
     * @param newSelectorId matched selector id
     * @param newRuleId matched rule id
     * @return context copy with refreshed route identity
     */
    public AgentRequestContext withSelectorAndRule(final String newSelectorId, final String newRuleId) {
        return new AgentRequestContext(requestId, trafficType, newSelectorId, newRuleId, configurationVersion,
                tenant, subject, target, operation, protocolVersion, sessionId, attribution);
    }

    public AgentRequestContext withTarget(final String resolvedTarget, final String resolvedOperation, final String resolvedProtocolVersion) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, configurationVersion, tenant, subject,
                resolvedTarget, resolvedOperation, resolvedProtocolVersion, sessionId, attribution);
    }

    public AgentRequestContext withConfigurationVersion(final long version) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, version, tenant, subject, target, operation, protocolVersion, sessionId, attribution);
    }

    public AgentRequestContext withApiKeyId(final String internalId) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, configurationVersion, tenant, subject,
                target, operation, protocolVersion, sessionId, new Attribution(internalId, attribution.modelRoute(), attribution.promptId(), attribution.promptVersion()));
    }

    /**
     * Preserve the operator-owned virtual model identity independently of the attempted provider model.
     * @param alias logical model
     * @param targetId selected configured pool member
     * @param revision admitted policy revision
     * @return enriched event context
     */
    public AgentRequestContext withModelRoute(final String alias, final String targetId, final long revision) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, configurationVersion, tenant, subject,
                target, operation, protocolVersion, sessionId, new Attribution(attribution.apiKeyId(),
                        new ModelRoute(alias, targetId, revision), attribution.promptId(), attribution.promptVersion()));
    }

    /**
     * Get the admitted model route.
     * @return virtual-model route for an admitted attempt or null for legacy routes
     */
    public ModelRoute getModelRoute() {
        return attribution.modelRoute();
    }

    /**
     * Attach the selected prompt release without changing the model route or API key.
     * @param id prompt identifier
     * @param version prompt version
     * @return context with the selected release
     */
    public AgentRequestContext withPromptRevision(final String id, final String version) {
        return new AgentRequestContext(requestId, trafficType, selectorId, ruleId, configurationVersion, tenant, subject,
                target, operation, protocolVersion, sessionId, new Attribution(attribution.apiKeyId(), attribution.modelRoute(), id, version));
    }

    public String getPromptId() {
        return attribution.promptId();
    }

    public String getPromptVersion() {
        return attribution.promptVersion();
    }

    public String getApiKeyId() {
        return attribution.apiKeyId();
    }

    public String getRequestId() {
        return requestId;
    }

    public String getTrafficType() {
        return trafficType;
    }

    public String getSelectorId() {
        return selectorId;
    }

    public String getRuleId() {
        return ruleId;
    }

    public Long getConfigurationVersion() {
        return configurationVersion;
    }

    public String getTenant() {
        return tenant;
    }

    public String getSubject() {
        return subject;
    }

    public String getTarget() {
        return target;
    }

    public String getOperation() {
        return operation;
    }

    public String getProtocolVersion() {
        return protocolVersion;
    }

    public String getSessionId() {
        return sessionId;
    }

    /**
     * Metadata for a specific upstream selection, suitable for events but not unrestricted metric labels.
     * @param alias logical model
     * @param targetId configured target identifier
     * @param revision immutable policy revision
     */
    public record ModelRoute(String alias, String targetId, long revision) { }

    private record Attribution(String apiKeyId, ModelRoute modelRoute, String promptId, String promptVersion) {
        private static final Attribution EMPTY = new Attribution(null, null, null, null);
    }
}
