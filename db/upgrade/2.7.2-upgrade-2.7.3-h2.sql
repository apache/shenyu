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
-- Fresh 2.7.2 databases already have logged, the identity constraint and token_version.
ALTER TABLE selector ALTER COLUMN IF EXISTS loged RENAME TO logged;
ALTER TABLE rule ALTER COLUMN IF EXISTS loged RENAME TO logged;

-- Allow bounded, versioned AI model routing policies in selector handles.
ALTER TABLE selector ALTER COLUMN handle VARCHAR(4000);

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
-- H2 generates a separate name for the index backing the 2.7.2 constraint.
ALTER TABLE instance_info ADD CONSTRAINT IF NOT EXISTS uk_instance_info_identity
    UNIQUE (namespace_id, instance_ip, instance_port, instance_type);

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
ALTER TABLE dashboard_user ADD COLUMN IF NOT EXISTS token_version INT NOT NULL DEFAULT 0;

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

-- AI request id plugin: one logical request id shared by AI governance and upstream attempts.
INSERT IGNORE INTO `plugin` (`id`, `name`, `role`, `sort`, `config`, `enabled`) VALUES ('71', 'aiRequestId', 'Ai', 168, null, '0');
INSERT IGNORE INTO plugin_handle (`id`, `plugin_id`,`field`,`label`,`data_type`,`type`,`sort`,`ext_obj`) VALUES ('1960000000000001070', '71', 'responseHeaderEnabled', 'responseHeaderEnabled', 3, 2, 0, '{"required":"0","defaultValue":"true","rule":""}');
INSERT IGNORE INTO `namespace_plugin_rel` (`id`,`namespace_id`,`plugin_id`, `config`, `sort`, `enabled`, `date_created`, `date_updated`) VALUES ('1960000000000001071','649330b6-c2d7-4edc-be8e-8a54df9eb385','71', NULL, 168, 0, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001072', '1346775491550474240', 'aiRequestId', 'aiRequestId', '/plug/aiRequestId', 'aiRequestId', 1, 0, 'pic-center', 0, 0, '', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001073', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:add', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001074', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:query', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001075', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:edit', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001076', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:delete', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001077', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:add', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001078', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:query', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001079', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:edit', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001080', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:delete', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1960000000000001081', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestId:modify', 1, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001082', '1346358560427216896', '1960000000000001072', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001083', '1346358560427216896', '1960000000000001073', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001084', '1346358560427216896', '1960000000000001074', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001085', '1346358560427216896', '1960000000000001075', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001086', '1346358560427216896', '1960000000000001076', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001087', '1346358560427216896', '1960000000000001077', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001088', '1346358560427216896', '1960000000000001078', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001089', '1346358560427216896', '1960000000000001079', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001090', '1346358560427216896', '1960000000000001080', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT IGNORE INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1960000000000001091', '1346358560427216896', '1960000000000001081', '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');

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

-- Plugin anchor ordering
ALTER TABLE plugin ADD COLUMN sort_after VARCHAR(1024);
ALTER TABLE plugin ADD COLUMN sort_before VARCHAR(1024);
ALTER TABLE namespace_plugin_rel ADD COLUMN sort_after VARCHAR(1024);
ALTER TABLE namespace_plugin_rel ADD COLUMN sort_before VARCHAR(1024);

-- Versioned AI prompt manifests, evaluation receipts and tenant release snapshots.
CREATE TABLE IF NOT EXISTS ai_prompt_registry (
    record_key VARCHAR(64) NOT NULL PRIMARY KEY,
    record_kind VARCHAR(16) NOT NULL,
    generation BIGINT NOT NULL,
    content CLOB NOT NULL
);

INSERT IGNORE INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1980510000000000021', p.id, 'registryAlias', 'registryAlias', 2, 2, 5, '{"required":"0","rule":""}', CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM plugin p WHERE p.name = 'aiPrompt'
    AND NOT EXISTS (SELECT 1 FROM plugin_handle h WHERE h.plugin_id = p.id AND h.field = 'registryAlias' AND h.type = 2);

INSERT IGNORE INTO resource (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
SELECT '1980510000000000001', p.id, 'Prompt registry read', '', '', '', 2, 1, '', 1, 0, 'plugin:aiPromptRegistry:read', 1, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource p WHERE p.name = 'aiPrompt' AND p.resource_type = 1
    AND NOT EXISTS (SELECT 1 FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:read');
INSERT IGNORE INTO permission (id, object_id, resource_id, date_created, date_updated)
SELECT '1980510000000000011', '1346358560427216896', r.id, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:read'
    AND NOT EXISTS (SELECT 1 FROM permission g WHERE g.object_id = '1346358560427216896' AND g.resource_id = r.id);
INSERT IGNORE INTO resource (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
SELECT '1980510000000000002', p.id, 'Prompt registry edit', '', '', '', 2, 2, '', 1, 0, 'plugin:aiPromptRegistry:edit', 1, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource p WHERE p.name = 'aiPrompt' AND p.resource_type = 1
    AND NOT EXISTS (SELECT 1 FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:edit');
INSERT IGNORE INTO permission (id, object_id, resource_id, date_created, date_updated)
SELECT '1980510000000000012', '1346358560427216896', r.id, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:edit'
    AND NOT EXISTS (SELECT 1 FROM permission g WHERE g.object_id = '1346358560427216896' AND g.resource_id = r.id);
INSERT IGNORE INTO resource (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
SELECT '1980510000000000003', p.id, 'Prompt registry evaluate', '', '', '', 2, 3, '', 1, 0, 'plugin:aiPromptRegistry:evaluate', 1, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource p WHERE p.name = 'aiPrompt' AND p.resource_type = 1
    AND NOT EXISTS (SELECT 1 FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:evaluate');
INSERT IGNORE INTO permission (id, object_id, resource_id, date_created, date_updated)
SELECT '1980510000000000013', '1346358560427216896', r.id, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:evaluate'
    AND NOT EXISTS (SELECT 1 FROM permission g WHERE g.object_id = '1346358560427216896' AND g.resource_id = r.id);
INSERT IGNORE INTO resource (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
SELECT '1980510000000000004', p.id, 'Prompt registry publish', '', '', '', 2, 4, '', 1, 0, 'plugin:aiPromptRegistry:publish', 1, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource p WHERE p.name = 'aiPrompt' AND p.resource_type = 1
    AND NOT EXISTS (SELECT 1 FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:publish');
INSERT IGNORE INTO permission (id, object_id, resource_id, date_created, date_updated)
SELECT '1980510000000000014', '1346358560427216896', r.id, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM resource r WHERE r.perms = 'plugin:aiPromptRegistry:publish'
    AND NOT EXISTS (SELECT 1 FROM permission g WHERE g.object_id = '1346358560427216896' AND g.resource_id = r.id);
