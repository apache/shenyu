-- Licensed to the Apache Software Foundation (ASF) under one
-- or more contributor license agreements.  See the NOTICE file
-- distributed with this work for additional information
-- regarding copyright ownership.  The ASF licenses this file
-- to you under the Apache License, Version 2.0 (the
-- "License"); you may not use this file except in compliance
-- with the License.  You may obtain a copy of the License at
--
--     http://www.apache.org/licenses/LICENSE-2.0
--
-- Unless required by applicable law or agreed to in writing, software
-- distributed under the License is distributed on an "AS IS" BASIS,
-- WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
-- See the License for the specific language governing permissions and
-- limitations under the License.

-- this file works for H2.
ALTER TABLE selector RENAME COLUMN loged TO logged;
ALTER TABLE rule RENAME COLUMN loged TO logged;

-- Move Agent Gateway ahead of the AI governance chain for existing installs.
-- Preserve deliberate custom orders: only the old default sort value changes.
UPDATE plugin SET sort = 169 WHERE name = 'agentGateway' AND sort = 198;
UPDATE namespace_plugin_rel SET sort = 169
WHERE sort = 198
  AND plugin_id IN (SELECT id FROM plugin WHERE name = 'agentGateway');

-- Stop all Admin writers and back up instance_info before this one-time migration.
-- Retain the latest heartbeat, then latest update/create timestamp, then greatest id.
-- Rows upgraded from 2.7.1 have heartbeat 0 and are ordered by timestamps and id.
DELETE FROM instance_info duplicate_instance
WHERE EXISTS (
    SELECT 1 FROM instance_info retained_instance WHERE
    retained_instance.namespace_id = duplicate_instance.namespace_id
    AND retained_instance.instance_ip = duplicate_instance.instance_ip
    AND retained_instance.instance_port = duplicate_instance.instance_port
    AND retained_instance.instance_type = duplicate_instance.instance_type
    AND (retained_instance.last_heart_beat_time > duplicate_instance.last_heart_beat_time
        OR (retained_instance.last_heart_beat_time = duplicate_instance.last_heart_beat_time
            AND retained_instance.date_updated > duplicate_instance.date_updated)
        OR (retained_instance.last_heart_beat_time = duplicate_instance.last_heart_beat_time
            AND retained_instance.date_updated = duplicate_instance.date_updated
            AND retained_instance.date_created > duplicate_instance.date_created)
        OR (retained_instance.last_heart_beat_time = duplicate_instance.last_heart_beat_time
            AND retained_instance.date_updated = duplicate_instance.date_updated
            AND retained_instance.date_created = duplicate_instance.date_created
            AND retained_instance.id > duplicate_instance.id))
);
CREATE UNIQUE INDEX uk_instance_info_identity ON instance_info (namespace_id, instance_ip, instance_port, instance_type);

-- Preserve complete API-debug request headers.
ALTER TABLE mock_request_record ALTER COLUMN header CLOB;

-- Agent Gateway OpenAPI import ownership: Admin-only provenance, never synchronized to gateways.
-- Stop Admin writers and back up rule before this one-time migration: handle expands to CLOB.
CREATE TABLE agent_gateway_import (
    id VARCHAR(128) NOT NULL PRIMARY KEY,
    rule_id VARCHAR(128) NOT NULL,
    namespace_id VARCHAR(50) NOT NULL,
    manifest CLOB NOT NULL,
    date_created TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP,
    date_updated TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP
);
CREATE UNIQUE INDEX uk_agent_gateway_import_rule ON agent_gateway_import (rule_id);
ALTER TABLE rule ALTER COLUMN handle CLOB;

CREATE TABLE IF NOT EXISTS registration_fencing_target (
    id VARCHAR(128) NOT NULL PRIMARY KEY,
    date_created TIMESTAMP NOT NULL,
    date_updated TIMESTAMP NOT NULL,
    domain_id VARCHAR(128) NOT NULL,
    namespace_id VARCHAR(64) NOT NULL,
    selector_id VARCHAR(128) NOT NULL,
    plugin_id VARCHAR(128) NOT NULL,
    protocol VARCHAR(32) NOT NULL,
    host VARCHAR(255) NOT NULL,
    port INTEGER NOT NULL,
    principal_id VARCHAR(128) NOT NULL,
    enabled TINYINT NOT NULL,
    state VARCHAR(16) NOT NULL,
    generation BIGINT NOT NULL,
    owner_startup_id VARCHAR(64),
    session_id VARCHAR(128),
    last_sequence BIGINT NOT NULL,
    last_payload CLOB,
    last_result CLOB,
    last_request_id VARCHAR(64),
    last_request_payload CLOB,
    retired_startups CLOB,
    CONSTRAINT uk_registration_fencing_target_address UNIQUE (selector_id, host, port)
);
CREATE INDEX IF NOT EXISTS idx_registration_fencing_target_address
    ON registration_fencing_target (namespace_id, host, port);
CREATE INDEX IF NOT EXISTS idx_fencing_domain_session
    ON registration_fencing_target (domain_id, session_id);

-- Revoke JWTs issued before a password change or an explicit revocation.
ALTER TABLE dashboard_user ADD COLUMN token_version INT NOT NULL DEFAULT 0;

-- Add AI Proxy selector fields for vendor-native requests.
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1898454000000000001', '50', 'mode', 'mode', 2, 1, 16, '{"required":"0","defaultValue":"converted","placeholder":"converted / passthrough","rule":""}');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1898454000000000002', '50', 'stripPrefix', 'stripPrefix', 2, 1, 17, '{"required":"0","placeholder":"/claude","rule":""}');

-- Add the opt-in rate limiter backend-failure policy selector.
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000001', '4', 'backendFailurePolicy', 'backendFailurePolicy', 3, 2, 5, '{"required":"0","defaultValue":"ALLOW","rule":""}');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000041', '10', 'paramFlowEnable', 'Parameter flow enable (0 or 1)', 1, 2, 20, '{"required":"0","defaultValue":"0","rule":"/^[01]$/"}');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000042', '10', 'paramFlowSource', 'Parameter source', 3, 2, 21, '{"required":"0","defaultValue":"HEADER","rule":""}');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000043', '10', 'paramFlowKey', 'Header or exchange attribute name', 2, 2, 22, '{"required":"0","defaultValue":"","rule":""}');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000044', '10', 'paramFlowMissingKeyPolicy', 'Missing parameter policy', 3, 2, 23, '{"required":"0","defaultValue":"SHARED_BUCKET","rule":""}');
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000002', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_ALLOW', 'ALLOW', 'ALLOW', 'Allow requests when the Redis backend fails', 0, 1);
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000003', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_REJECT', 'REJECT', 'REJECT', 'Reject requests when the Redis backend fails', 1, 1);
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000045', 'paramFlowSource', 'PARAM_FLOW_SOURCE_HEADER', 'HEADER', 'HEADER', 'Read the parameter from a request header', 0, 1);
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000046', 'paramFlowSource', 'PARAM_FLOW_SOURCE_EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'Read the parameter from an exchange attribute', 1, 1);
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000047', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SHARED_BUCKET', 'SHARED_BUCKET', 'SHARED_BUCKET', 'Apply a shared quota to missing values', 0, 1);
INSERT IGNORE INTO shenyu_dict (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`)
VALUES ('1890000000000000048', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SKIP', 'SKIP', 'SKIP', 'Skip parameter flow control for missing values', 1, 1);

-- Namespace-scoped role bindings. user_role keeps the global bindings.
CREATE TABLE IF NOT EXISTS namespace_user_role (
    id VARCHAR(128) NOT NULL PRIMARY KEY,
    namespace_id VARCHAR(50) NOT NULL,
    user_id VARCHAR(128) NOT NULL,
    role_id VARCHAR(128) NOT NULL,
    date_created TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP,
    date_updated TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP
);
CREATE UNIQUE INDEX IF NOT EXISTS uk_namespace_user_role_ns_user_role
    ON namespace_user_role (namespace_id, user_id, role_id);
CREATE INDEX IF NOT EXISTS idx_namespace_user_role_user_ns
    ON namespace_user_role (user_id, namespace_id);

-- Optional Divide response-body idle interval in milliseconds.
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1890000000000000004', '5', 'streamIdleTimeout', 'streamIdleTimeout (ms)', 1, 2, 5, '{"required":"0","rule":""}');

-- Explicit publication of namespace-scoped Rewrite configuration.
CREATE TABLE IF NOT EXISTS rewrite_revision_scope (
    namespace_id VARCHAR(50) NOT NULL,
    latest_revision BIGINT NOT NULL,
    PRIMARY KEY (namespace_id)
);

CREATE TABLE IF NOT EXISTS rewrite_revision (
    namespace_id VARCHAR(50) NOT NULL,
    revision BIGINT NOT NULL,
    base_revision BIGINT NOT NULL,
    digest VARCHAR(64) NOT NULL,
    payload CLOB NOT NULL,
    PRIMARY KEY (namespace_id, revision)
);

CREATE TABLE IF NOT EXISTS rewrite_revision_target (
    namespace_id VARCHAR(50) NOT NULL,
    target_id VARCHAR(128) NOT NULL,
    revision BIGINT NOT NULL,
    PRIMARY KEY (namespace_id, target_id)
);
