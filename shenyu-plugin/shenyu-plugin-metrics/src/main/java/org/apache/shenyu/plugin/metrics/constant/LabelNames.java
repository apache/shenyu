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

package org.apache.shenyu.plugin.metrics.constant;

/**
 * The Label names.
 */
public final class LabelNames {

    public static final String AGENT_ADMISSION_INFLIGHT = "shenyu_agent_admission_inflight";

    public static final String AGENT_ADMISSION_QUEUED = "shenyu_agent_admission_queued";

    public static final String AGENT_ADMISSION_INFLIGHT_LIMIT = "shenyu_agent_admission_inflight_limit";

    public static final String AGENT_ADMISSION_QUEUE_LIMIT = "shenyu_agent_admission_queue_limit";

    public static final String AGENT_ADMISSION_REJECTIONS_TOTAL = "shenyu_agent_admission_rejections_total";

    public static final String AGENT_REQUESTS_TOTAL = "shenyu_agent_requests_total";

    public static final String AGENT_REQUEST_LATENCY = "shenyu_agent_request_latency_millis";

    public static final String AGENT_REQUESTS_INFLIGHT = "shenyu_agent_requests_inflight";

    public static final String AGENT_AI_ATTEMPTS_TOTAL = "shenyu_agent_ai_attempts_total";

    public static final String AGENT_AI_ATTEMPT_LATENCY = "shenyu_agent_ai_attempt_latency_millis";

    public static final String AGENT_CATALOG_OBSERVATIONS_TOTAL = "shenyu_agent_catalog_observations_total";

    public static final String AUTHENTICATION_REJECTIONS_TOTAL = "shenyu_authentication_rejections_total";

    /** Remote catalog discovery attempts over active instance lifetimes. */
    public static final String AGENT_MCP_CATALOG_REFRESH_TOTAL = "shenyu_agent_mcp_catalog_refresh_total";

    /** Failed current remote catalog discovery attempts. */
    public static final String AGENT_MCP_CATALOG_FAILURES_TOTAL = "shenyu_agent_mcp_catalog_failures_total";

    /** Successful discovery after failures in the same configuration. */
    public static final String AGENT_MCP_CATALOG_RECOVERIES_TOTAL = "shenyu_agent_mcp_catalog_recoveries_total";

    /** Active catalogs whose configuration contains remote targets. */
    public static final String AGENT_MCP_CATALOG_CONFIGURED = "shenyu_agent_mcp_catalog_configured";

    /** Active catalogs currently publishing remote directories. */
    public static final String AGENT_MCP_CATALOG_AVAILABLE = "shenyu_agent_mcp_catalog_available";

    /** Active catalogs with a current validation or refresh failure. */
    public static final String AGENT_MCP_CATALOG_FAILURE_ACTIVE = "shenyu_agent_mcp_catalog_failure_active";

    /** Largest bounded consecutive failure streak among active catalogs. */
    public static final String AGENT_MCP_CATALOG_CONSECUTIVE_FAILURES = "shenyu_agent_mcp_catalog_consecutive_failures";

    /** Largest age since the current configuration last published, or -1 before success. */
    public static final String AGENT_MCP_CATALOG_LAST_SUCCESS_AGE_SECONDS = "shenyu_agent_mcp_catalog_last_success_age_seconds";

    /** Bounded shadow/enforce policy decisions for Agent governance. */
    public static final String AGENT_GOVERNANCE_DECISIONS_TOTAL = "shenyu_agent_governance_decisions_total";

    /** Records accepted at the logging queue admission boundary, not backend deliveries. */
    public static final String LOGGING_QUEUE_ACCEPTED_TOTAL = "shenyu_logging_queue_accepted_total";

    /** Records rejected at the logging queue admission boundary, not backend failures. */
    public static final String LOGGING_QUEUE_DROPPED_TOTAL = "shenyu_logging_queue_dropped_total";

    /** Queued records, aggregated by collector implementation and queue mode. */
    public static final String LOGGING_QUEUE_SIZE = "shenyu_logging_queue_size";

    /** Effective admission capacity, aggregated by collector implementation and queue mode. */
    public static final String LOGGING_QUEUE_CAPACITY = "shenyu_logging_queue_capacity";

    /** Completed authenticated, parsed MCP logical calls, labelled only by outcome. */
    public static final String AGENT_MCP_CALLS_TOTAL = "shenyu_agent_mcp_calls_total";

    /** Time from validated MCP call parsing through terminal response writing. */
    public static final String AGENT_MCP_CALL_LATENCY = "shenyu_agent_mcp_call_latency_millis";
    
    /**
     * The constant REQUEST_TOTAL.
     */
    public static final String REQUEST_TOTAL = "shenyu_request_total";
    
    /**
     * The constant REQUEST_TYPE_TOTAL.
     */
    public static final String REQUEST_TYPE_TOTAL = "shenyu_request_type_total";
    
    /**
     * The constant REQUEST_THROW_TOTAL.
     */
    public static final String REQUEST_THROW_TOTAL = "shenyu_request_throw_total";
    
    /**
     * The constant EXECUTE_LATENCY_NAME.
     */
    public static final String EXECUTE_LATENCY_NAME = "shenyu_execute_latency_millis";

    /**
     * The constant RATELIMITER_REQUEST_RESTRICT_TOTAL.
     */
    public static final String RATELIMITER_REQUEST_RESTRICT_TOTAL = "shenyu_ratelimiter_request_restrict_total";

    /**
     * The constant SENTINEL_REQUEST_RESTRICT_TOTAL.
     */
    public static final String SENTINEL_REQUEST_RESTRICT_TOTAL = "shenyu_sentinel_request_restrict_total";

    /**
     * The constant SENTINEL_REQUEST_CIRCUITBREAKER_TOTAL.
     */
    public static final String SENTINEL_REQUEST_CIRCUITBREAKER_TOTAL = "shenyu_sentinel_request_circuitbreaker_total";

    /**
     * The constant RESILIENCE4J_REQUEST_RESTRICT_TOTAL.
     */
    public static final String RESILIENCE4J_REQUEST_RESTRICT_TOTAL = "shenyu_resilience4j_request_restrict_total";

    /**
     * The constant RESILIENCE4J_REQUEST_CIRCUITBREAKER_TOTAL.
     */
    public static final String RESILIENCE4J_REQUEST_CIRCUITBREAKER_TOTAL = "shenyu_resilience4j_request_circuitbreaker_total";

    /**
     * The constant HYSTRIX_REQUEST_CIRCUITBREAKER_TOTAL.
     */
    public static final String HYSTRIX_REQUEST_CIRCUITBREAKER_TOTAL = "shenyu_hystrix_request_circuitbreaker_total";

    /** Active gateway requests currently executing in the web handler. */
    public static final String GATEWAY_REQUESTS_INFLIGHT = "shenyu_gateway_requests_inflight";

    /** Active long-lived gateway streams grouped by bounded protocol label (sse, websocket). */
    public static final String GATEWAY_STREAMS_ACTIVE = "shenyu_gateway_streams_active";

    /** AI Proxy sessions finishing on superseded configuration. */
    public static final String AI_PROXY_STREAMS_RETIRING = "shenyu_ai_proxy_streams_retiring";

    /** Shortest remaining grace across all retiring AI Proxy sessions. */
    public static final String AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS = "shenyu_ai_proxy_stream_retirement_grace_remaining_seconds";

    /** MCP Server sessions and detached servers finishing on superseded configuration. */
    public static final String MCP_SERVER_SESSIONS_RETIRING = "shenyu_mcp_server_sessions_retiring";

    /** Shortest remaining grace across all retiring MCP Server sessions. */
    public static final String MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS = "shenyu_mcp_server_session_retirement_grace_remaining_seconds";

    /** Gateway draining state (0 = serving, 1 = draining). */
    public static final String GATEWAY_DRAINING = "shenyu_gateway_draining";

    /** Active worker threads in the gateway data-plane thread pool. */
    public static final String GATEWAY_THREADPOOL_ACTIVE_THREADS = "shenyu_gateway_threadpool_active_threads";

    /** Configured maximum worker threads in the gateway data-plane thread pool. */
    public static final String GATEWAY_THREADPOOL_MAX_THREADS = "shenyu_gateway_threadpool_max_threads";

    /** Queued task backlog in the gateway data-plane thread pool. */
    public static final String GATEWAY_THREADPOOL_QUEUE_SIZE = "shenyu_gateway_threadpool_queue_size";

    /** Cumulative rejected executions in the gateway data-plane thread pool. */
    public static final String GATEWAY_THREADPOOL_REJECTED_TOTAL = "shenyu_gateway_threadpool_rejected_total";

    /** Current pending HTTP client connection acquisitions grouped by bounded pool label. */
    public static final String HTTPCLIENT_POOL_PENDING_ACQUIRES = "shenyu_httpclient_pool_pending_acquires";

    /** Configured maximum connections per HTTP client pool. */
    public static final String HTTPCLIENT_POOL_MAX_CONNECTIONS = "shenyu_httpclient_pool_max_connections";

    /** Configured maximum pending connection acquisitions per HTTP client pool. */
    public static final String HTTPCLIENT_POOL_MAX_PENDING_ACQUIRES = "shenyu_httpclient_pool_max_pending_acquires";

    /** Cumulative HTTP client connection acquisitions grouped by pool and outcome labels. */
    public static final String HTTPCLIENT_POOL_ACQUIRE_TOTAL = "shenyu_httpclient_pool_acquire_total";
}
