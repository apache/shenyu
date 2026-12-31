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

-- this file works for MySQL.
-- Fresh 2.7.2 installs already use logged. Only skip the rename when logged is the sole matching column.
SET @shenyu_ddl = (
    SELECT IF(COUNT(*) = 1 AND MAX(column_name) = 'logged', 'DO 0',
              'ALTER TABLE `selector` RENAME COLUMN `loged` TO `logged`')
    FROM information_schema.columns
    WHERE table_schema = DATABASE() AND table_name = 'selector' AND column_name IN ('loged', 'logged')
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

SET @shenyu_ddl = (
    SELECT IF(COUNT(*) = 1 AND MAX(column_name) = 'logged', 'DO 0',
              'ALTER TABLE `rule` RENAME COLUMN `loged` TO `logged`')
    FROM information_schema.columns
    WHERE table_schema = DATABASE() AND table_name = 'rule' AND column_name IN ('loged', 'logged')
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- Allow bounded, versioned AI model routing policies in selector handles.
ALTER TABLE `selector` MODIFY COLUMN `handle` VARCHAR(4000) NULL COMMENT 'selector handle JSON';

-- Move Agent Gateway ahead of the AI governance chain for existing installs.
-- Preserve deliberate custom orders: only the old default sort value changes.
UPDATE `plugin` SET `sort` = 169 WHERE `name` = 'agentGateway' AND `sort` = 198;
UPDATE `namespace_plugin_rel` SET `sort` = 169
WHERE `sort` = 198
  AND `plugin_id` IN (SELECT `id` FROM `plugin` WHERE `name` = 'agentGateway');

-- Stop all Admin writers and back up instance_info before this one-time migration.
-- Retain the latest heartbeat, then latest update/create timestamp, then greatest id.
-- Rows upgraded from 2.7.1 have heartbeat 0 and are ordered by timestamps and id.
DELETE duplicate_instance FROM instance_info duplicate_instance
JOIN instance_info retained_instance ON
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
            AND retained_instance.id > duplicate_instance.id));
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,instance_ip,instance_port,instance_type',
              'DO 0', 'CREATE UNIQUE INDEX uk_instance_info_identity ON instance_info (namespace_id, instance_ip, instance_port, instance_type)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'instance_info'
      AND index_name = 'uk_instance_info_identity' AND non_unique = 0
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- Preserve complete API-debug request headers, including long Authorization values.
-- Stop Admin writers and back up mock_request_record before the one-time migration.
ALTER TABLE mock_request_record MODIFY COLUMN header TEXT CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'the request param in header';

-- Clarify existing instance states; stored numeric values are unchanged.
ALTER TABLE `instance_info` MODIFY COLUMN `instance_state` tinyint(4) NOT NULL COMMENT '0-deleted 1-online 2-offline';

-- Agent Gateway OpenAPI import ownership: Admin-only provenance, never synchronized to gateways.
-- Stop Admin writers and back up rule before this one-time migration: handle expands to MEDIUMTEXT.
CREATE TABLE `agent_gateway_import`  (
  `id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'primary key id',
  `rule_id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'target agent gateway rule id',
  `namespace_id` varchar(50) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'namespace id',
  `manifest` mediumtext CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'per-source import ownership manifest',
  `date_created` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) COMMENT 'create time',
  `date_updated` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3) COMMENT 'update time',
  PRIMARY KEY (`id`) USING BTREE
) ENGINE = InnoDB CHARACTER SET = utf8mb4 COLLATE = utf8mb4_unicode_ci ROW_FORMAT = Dynamic COMMENT 'agent gateway openapi import ownership';
CREATE UNIQUE INDEX uk_agent_gateway_import_rule ON `agent_gateway_import` (`rule_id`);
ALTER TABLE `rule` MODIFY COLUMN `handle` MEDIUMTEXT;
-- Rule update events snapshot the full handle into operation_record_log.context.
ALTER TABLE `operation_record_log` MODIFY COLUMN `context` MEDIUMTEXT CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'log context';

CREATE TABLE IF NOT EXISTS `registration_fencing_target` (
    `id` varchar(128) NOT NULL,
    `date_created` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
    `date_updated` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3),
    `domain_id` varchar(128) NOT NULL,
    `namespace_id` varchar(64) NOT NULL,
    `selector_id` varchar(128) NOT NULL,
    `plugin_id` varchar(128) NOT NULL,
    `protocol` varchar(32) NOT NULL,
    `host` varchar(255) NOT NULL,
    `port` int NOT NULL,
    `principal_id` varchar(128) NOT NULL,
    `enabled` tinyint NOT NULL,
    `state` varchar(16) NOT NULL,
    `generation` bigint NOT NULL,
    `owner_startup_id` varchar(64) DEFAULT NULL,
    `session_id` varchar(128) DEFAULT NULL,
    `last_sequence` bigint NOT NULL,
    `last_payload` text,
    `last_result` text,
    `last_request_id` varchar(64) DEFAULT NULL,
    `last_request_payload` text,
    `retired_startups` text,
    PRIMARY KEY (`id`),
    UNIQUE KEY `uk_registration_fencing_target_address` (`selector_id`, `host`, `port`),
    KEY `idx_registration_fencing_target_address` (`namespace_id`, `host`, `port`),
    KEY `idx_fencing_domain_session` (`domain_id`, `session_id`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- Revoke JWTs issued before a password change or an explicit revocation.
SET @shenyu_ddl = (
    SELECT IF(COUNT(*) = 1, 'DO 0',
              'ALTER TABLE dashboard_user ADD COLUMN token_version INT NOT NULL DEFAULT 0 COMMENT ''token version used to revoke issued JWTs''')
    FROM information_schema.columns
    WHERE table_schema = DATABASE() AND table_name = 'dashboard_user' AND column_name = 'token_version'
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- Add AI Proxy selector fields for vendor-native requests.
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1898454000000000001', '50', 'mode', 'mode', 2, 1, 16, '{"required":"0","defaultValue":"converted","placeholder":"converted / passthrough","rule":""}');
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`)
VALUES ('1898454000000000002', '50', 'stripPrefix', 'stripPrefix', 2, 1, 17, '{"required":"0","placeholder":"/claude","rule":""}');

-- Add the opt-in rate limiter backend-failure policy selector.
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
SELECT '1890000000000000001', '4', 'backendFailurePolicy', 'backendFailurePolicy', 3, 2, 5, '{"required":"0","defaultValue":"ALLOW","rule":""}', '2026-10-30 00:00:00', '2026-10-30 00:00:00'
FROM DUAL WHERE NOT EXISTS (
    SELECT 1 FROM plugin_handle WHERE id = '1890000000000000001' AND plugin_id = '4' AND field = 'backendFailurePolicy' AND type = 2
);
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
VALUES ('1890000000000000041', '10', 'paramFlowEnable', 'Parameter flow enable (0 or 1)', 1, 2, 20, '{"required":"0","defaultValue":"0","rule":"/^[01]$/"}', '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
VALUES ('1890000000000000042', '10', 'paramFlowSource', 'Parameter source', 3, 2, 21, '{"required":"0","defaultValue":"HEADER","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
VALUES ('1890000000000000043', '10', 'paramFlowKey', 'Header or exchange attribute name', 2, 2, 22, '{"required":"0","defaultValue":"","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
VALUES ('1890000000000000044', '10', 'paramFlowMissingKeyPolicy', 'Missing parameter policy', 3, 2, 23, '{"required":"0","defaultValue":"SHARED_BUCKET","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
SELECT '1890000000000000002', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_ALLOW', 'ALLOW', 'ALLOW', 'Allow requests when the Redis backend fails', 0, 1, '2026-10-30 00:00:00', '2026-10-30 00:00:00'
FROM DUAL WHERE NOT EXISTS (
    SELECT 1 FROM shenyu_dict WHERE id = '1890000000000000002' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_ALLOW'
);
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
SELECT '1890000000000000003', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_REJECT', 'REJECT', 'REJECT', 'Reject requests when the Redis backend fails', 1, 1, '2026-10-30 00:00:00', '2026-10-30 00:00:00'
FROM DUAL WHERE NOT EXISTS (
    SELECT 1 FROM shenyu_dict WHERE id = '1890000000000000003' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_REJECT'
);
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
VALUES ('1890000000000000045', 'paramFlowSource', 'PARAM_FLOW_SOURCE_HEADER', 'HEADER', 'HEADER', 'Read the parameter from a request header', 0, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
VALUES ('1890000000000000046', 'paramFlowSource', 'PARAM_FLOW_SOURCE_EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'Read the parameter from an exchange attribute', 1, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
VALUES ('1890000000000000047', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SHARED_BUCKET', 'SHARED_BUCKET', 'SHARED_BUCKET', 'Apply a shared quota to missing values', 0, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00');
INSERT INTO `shenyu_dict` (`id`, `type`, `dict_code`, `dict_name`, `dict_value`, `desc`, `sort`, `enabled`, `date_created`, `date_updated`)
VALUES ('1890000000000000048', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SKIP', 'SKIP', 'SKIP', 'Skip parameter flow control for missing values', 1, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00');

-- AI request id plugin: one logical request id shared by AI governance and upstream attempts.
INSERT INTO `plugin` VALUES ('71', 'aiRequestId', NULL, 'Ai', 168, 0, '2026-11-10 00:00:00', '2026-11-10 00:00:00', NULL);
INSERT INTO `plugin_handle` VALUES ('1960000000000001070', '71', 'responseHeaderEnabled', 'responseHeaderEnabled', 3, 2, 0, '{"required":"0","defaultValue":"true","rule":""}', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `namespace_plugin_rel` (`id`,`namespace_id`,`plugin_id`, `config`, `sort`, `enabled`, `date_created`, `date_updated`) VALUES ('1960000000000001071','649330b6-c2d7-4edc-be8e-8a54df9eb385','71', NULL, 168, 0, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000');
INSERT INTO `resource` VALUES ('1960000000000001072', '1346775491550474240', 'aiRequestId', 'aiRequestId', '/plug/aiRequestId', 'aiRequestId', 1, 0, 'pic-center', 0, 0, '', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001073', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:add', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001074', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:query', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001075', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:edit', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001076', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:delete', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001077', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:add', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001078', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:query', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001079', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:edit', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001080', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:delete', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `resource` VALUES ('1960000000000001081', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestId:modify', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001082', '1346358560427216896', '1960000000000001072', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001083', '1346358560427216896', '1960000000000001073', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001084', '1346358560427216896', '1960000000000001074', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001085', '1346358560427216896', '1960000000000001075', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001086', '1346358560427216896', '1960000000000001076', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001087', '1346358560427216896', '1960000000000001077', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001088', '1346358560427216896', '1960000000000001078', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001089', '1346358560427216896', '1960000000000001079', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001090', '1346358560427216896', '1960000000000001080', '2026-11-10 00:00:00', '2026-11-10 00:00:00');
INSERT INTO `permission` VALUES ('1960000000000001091', '1346358560427216896', '1960000000000001081', '2026-11-10 00:00:00', '2026-11-10 00:00:00');

-- Namespace-scoped role bindings. user_role keeps the global bindings.
CREATE TABLE IF NOT EXISTS `namespace_user_role` (
  `id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'primary key id',
  `namespace_id` varchar(50) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'namespace_id',
  `user_id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'user primary key',
  `role_id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'role primary key',
  `date_created` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) COMMENT 'create time',
  `date_updated` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3) COMMENT 'update time',
  PRIMARY KEY (`id`) USING BTREE
) ENGINE = InnoDB CHARACTER SET = utf8mb4 COLLATE = utf8mb4_unicode_ci COMMENT = 'namespace user and role bind table' ROW_FORMAT = Dynamic;
CREATE UNIQUE INDEX uk_namespace_user_role_ns_user_role ON `namespace_user_role` (namespace_id, user_id, role_id);
CREATE INDEX idx_namespace_user_role_user_ns ON `namespace_user_role` (user_id, namespace_id);

-- Optional Divide response-body idle interval in milliseconds.
INSERT INTO `plugin_handle` (`id`, `plugin_id`, `field`, `label`, `data_type`, `type`, `sort`, `ext_obj`, `date_created`, `date_updated`)
VALUES ('1890000000000000004', '5', 'streamIdleTimeout', 'streamIdleTimeout (ms)', 1, 2, 5, '{"required":"0","rule":""}', '2026-11-24 00:00:00', '2026-11-24 00:00:00');

-- Explicit publication of namespace-scoped Rewrite configuration.
CREATE TABLE IF NOT EXISTS rewrite_revision_scope (
    namespace_id VARCHAR(50) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
    latest_revision BIGINT NOT NULL,
    PRIMARY KEY (namespace_id)
) ENGINE=InnoDB;

CREATE TABLE IF NOT EXISTS rewrite_revision (
    namespace_id VARCHAR(50) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
    revision BIGINT NOT NULL,
    base_revision BIGINT NOT NULL,
    digest VARCHAR(64) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
    payload MEDIUMTEXT NOT NULL,
    PRIMARY KEY (namespace_id, revision)
) ENGINE=InnoDB;

CREATE TABLE IF NOT EXISTS rewrite_revision_target (
    namespace_id VARCHAR(50) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
    target_id VARCHAR(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
    revision BIGINT NOT NULL,
    PRIMARY KEY (namespace_id, target_id)
) ENGINE=InnoDB;

-- Plugin anchor ordering
ALTER TABLE plugin ADD COLUMN sort_after varchar(1024) NULL DEFAULT NULL COMMENT 'plugin names to sort after';
ALTER TABLE plugin ADD COLUMN sort_before varchar(1024) NULL DEFAULT NULL COMMENT 'plugin names to sort before';
ALTER TABLE namespace_plugin_rel ADD COLUMN sort_after varchar(1024) NULL DEFAULT NULL COMMENT 'plugin names to sort after';
ALTER TABLE namespace_plugin_rel ADD COLUMN sort_before varchar(1024) NULL DEFAULT NULL COMMENT 'plugin names to sort before';

-- Versioned AI prompt manifests, evaluation receipts and tenant release snapshots.
CREATE TABLE IF NOT EXISTS ai_prompt_registry (
    record_key VARCHAR(64) NOT NULL PRIMARY KEY,
    record_kind VARCHAR(16) NOT NULL,
    generation BIGINT NOT NULL,
    content MEDIUMTEXT NOT NULL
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
