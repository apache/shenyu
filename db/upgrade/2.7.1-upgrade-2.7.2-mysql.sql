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
INSERT INTO `plugin` VALUES ('67', 'sensitiveWord', null, 'Ai', 197, 0, '2026-09-21 00:00:00', '2026-09-21 00:00:00', null) ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684609', '67', 'url', 'url', 2, 3, 0, '{\"required\":\"0\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684610', '67', 'password', 'password', 2, 3, 1, '{\"required\":\"0\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684611', '67', 'database', 'database', 1, 3, 2, '{\"required\":\"0\",\"defaultValue\":\"0\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684612', '67', 'mode', 'mode', 2, 3, 3, '{\"required\":\"0\",\"defaultValue\":\"standalone\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684613', '67', 'master', 'master', 2, 3, 4, '{\"required\":\"0\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684614', '67', 'maxIdle', 'maxIdle', 1, 3, 5, '{\"required\":\"0\",\"defaultValue\":\"8\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684615', '67', 'minIdle', 'minIdle', 1, 3, 6, '{\"required\":\"0\",\"defaultValue\":\"0\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684616', '67', 'maxActive', 'maxActive', 1, 3, 7, '{\"required\":\"0\",\"defaultValue\":\"8\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684617', '67', 'maxWait', 'maxWait', 1, 3, 8, '{\"required\":\"0\",\"defaultValue\":\"-1\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684618', '67', 'redisKey', 'redisKey', 2, 2, 0, '{\"required\":\"0\",\"defaultValue\":\"shenyu:sensitive:words\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684619', '67', 'refreshIntervalSeconds', 'refreshIntervalSeconds', 1, 2, 1, '{\"required\":\"0\",\"defaultValue\":\"300\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684620', '67', 'failClosed', 'failClosed', 3, 2, 2, '{\"required\":\"0\",\"defaultValue\":\"false\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684621', '67', 'words', 'words', 2, 2, 3, '{\"required\":\"0\",\"placeholder\":\"words separated by commas or by new lines\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1942847622591684622', '67', 'maxBodySize', 'maxBodySize', 1, 2, 4, '{\"required\":\"0\",\"defaultValue\":\"0\",\"placeholder\":\"the largest body that is scanned, in bytes, 0 means unlimited\",\"rule\":\"\"}', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116905', '1346775491550474240', 'sensitiveWord', 'sensitiveWord', '/plug/sensitiveWord', 'sensitiveWord', 1, 0, 'pic-center', 0, 0, '', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116906', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:add', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116907', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:query', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116908', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:edit', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116909', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:delete', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116910', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:add', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116911', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:query', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116912', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:edit', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116913', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:delete', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (`id`, `parent_id`, `title`, `name`, `url`, `component`, `resource_type`, `sort`, `icon`, `is_leaf`, `is_route`, `perms`, `status`, `date_created`, `date_updated`) VALUES ('1953048313980116914', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWord:modify', 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `shenyu_dict` VALUES ('1679002911061737584', 'failClosed', 'FAIL_CLOSED', 'open', 'true', '', 1, 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `shenyu_dict` VALUES ('1679002911061737585', 'failClosed', 'FAIL_CLOSED', 'close', 'false', '', 2, 1, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303965', '1346358560427216896', '1953048313980116905', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303966', '1346358560427216896', '1953048313980116906', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303967', '1346358560427216896', '1953048313980116907', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303968', '1346358560427216896', '1953048313980116908', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303969', '1346358560427216896', '1953048313980116909', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303970', '1346358560427216896', '1953048313980116910', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303971', '1346358560427216896', '1953048313980116911', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303972', '1346358560427216896', '1953048313980116912', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303973', '1346358560427216896', '1953048313980116913', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` (`id`, `object_id`, `resource_id`, `date_created`, `date_updated`) VALUES ('1953049887387303974', '1346358560427216896', '1953048313980116914', '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `namespace_plugin_rel` (`id`,`namespace_id`,`plugin_id`, `config`, `sort`, `enabled`, `date_created`, `date_updated`) VALUES ('1907261515594055681', '649330b6-c2d7-4edc-be8e-8a54df9eb385', '67', null, 197, 0, '2026-09-21 00:00:00', '2026-09-21 00:00:00') ON DUPLICATE KEY UPDATE id = id;

-- add indexes to speed up the admin plugin snapshot and permission queries
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'plugin_id', 'DO 0',
              'ALTER TABLE `selector` ADD INDEX `idx_selector_plugin_id` (`plugin_id`) USING BTREE')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'selector' AND index_name = 'idx_selector_plugin_id' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'resource_id', 'DO 0',
              'ALTER TABLE `permission` ADD INDEX `idx_permission_resource_id` (`resource_id`) USING BTREE')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'permission' AND index_name = 'idx_permission_resource_id' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- Agent Gateway: keep upgrade seeds consistent with the fresh-install schema.
INSERT INTO `plugin` VALUES ('68', 'agentGateway', null, 'Ai', 198, 0, '2026-09-19 00:00:00', '2026-09-19 00:00:00', null) ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1960000000000001000', '68', 'trafficType', 'trafficType', 2, 2, 0, '{"required":"1","defaultValue":"LLM","rule":""}', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `plugin_handle` VALUES ('1960000000000001001', '68', 'responseRequestId', 'responseRequestId', 3, 2, 1, '{"required":"0","defaultValue":"false","rule":""}', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001010', '1346775491550474240', 'agentGateway', 'agentGateway', '/plug/agentGateway', 'agentGateway', 1, 0, 'pic-center', 0, 0, '', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001011', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:add', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001012', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:query', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001013', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:edit', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001014', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:delete', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001015', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:add', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001016', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:query', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001017', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:edit', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001018', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:delete', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` VALUES ('1960000000000001019', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGateway:modify', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001020', '1346358560427216896', '1960000000000001010', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001021', '1346358560427216896', '1960000000000001011', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001022', '1346358560427216896', '1960000000000001012', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001023', '1346358560427216896', '1960000000000001013', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001024', '1346358560427216896', '1960000000000001014', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001025', '1346358560427216896', '1960000000000001015', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001026', '1346358560427216896', '1960000000000001016', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001027', '1346358560427216896', '1960000000000001017', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001028', '1346358560427216896', '1960000000000001018', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1960000000000001029', '1346358560427216896', '1960000000000001019', '2026-09-19 00:00:00', '2026-09-19 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `namespace_plugin_rel` (`id`,`namespace_id`,`plugin_id`, `config`, `sort`, `enabled`, `date_created`, `date_updated`) VALUES ('1960000000000001030','649330b6-c2d7-4edc-be8e-8a54df9eb385','68', NULL, 198, 0, '2026-09-19 00:00:00.000', '2026-09-19 00:00:00.000') ON DUPLICATE KEY UPDATE id = id;

-- add index to speed up the meta data path uniqueness check
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,path', 'DO 0',
              'ALTER TABLE `meta_data` ADD INDEX `idx_meta_data_namespace_path` (`namespace_id`, `path`) USING BTREE')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'meta_data' AND index_name = 'idx_meta_data_namespace_path' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
-- Secondary indexes for namespace filtering, relation lookups and ordered listings.
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,plugin_id,selector_name', 'DO 0',
              'CREATE INDEX idx_selector_ns_plugin_name ON `selector` (namespace_id, plugin_id, selector_name)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'selector' AND index_name = 'idx_selector_ns_plugin_name' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,selector_id,rule_name', 'DO 0',
              'CREATE INDEX idx_rule_ns_selector_name ON `rule` (namespace_id, selector_id, rule_name)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'rule' AND index_name = 'idx_rule_ns_selector_name' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'path,namespace_id', 'DO 0',
              'CREATE INDEX idx_metadata_path_ns ON `meta_data` (path, namespace_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'meta_data' AND index_name = 'idx_metadata_path_ns' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,service_name', 'DO 0',
              'CREATE INDEX idx_metadata_ns_service ON `meta_data` (namespace_id, service_name)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'meta_data' AND index_name = 'idx_metadata_ns_service' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,app_name', 'DO 0',
              'CREATE INDEX idx_metadata_ns_app ON `meta_data` (namespace_id, app_name)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'meta_data' AND index_name = 'idx_metadata_ns_app' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,app_key', 'DO 0',
              'CREATE INDEX idx_app_auth_ns_key ON `app_auth` (namespace_id, app_key)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'app_auth' AND index_name = 'idx_app_auth_ns_key' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'auth_id', 'DO 0',
              'CREATE INDEX idx_auth_path_auth ON `auth_path` (auth_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'auth_path' AND index_name = 'idx_auth_path_auth' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'auth_id', 'DO 0',
              'CREATE INDEX idx_auth_param_auth ON `auth_param` (auth_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'auth_param' AND index_name = 'idx_auth_param_auth' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'object_id,resource_id', 'DO 0',
              'CREATE INDEX idx_permission_object_resource ON `permission` (object_id, resource_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'permission' AND index_name = 'idx_permission_object_resource' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
-- Retain the smallest existing id for each grant before enforcing uniqueness.
DELETE duplicate_permission FROM data_permission duplicate_permission
JOIN data_permission retained_permission
  ON duplicate_permission.user_id = retained_permission.user_id
 AND duplicate_permission.data_type = retained_permission.data_type
 AND duplicate_permission.data_id = retained_permission.data_id
 AND duplicate_permission.id > retained_permission.id;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'user_id,data_type,data_id', 'DO 0',
              'CREATE UNIQUE INDEX idx_data_permission_user_type ON `data_permission` (user_id, data_type, data_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'data_permission' AND index_name = 'idx_data_permission_user_type' AND non_unique = 0
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'api_id,tag_id', 'DO 0',
              'CREATE INDEX idx_tag_relation_api_tag ON `tag_relation` (api_id, tag_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'tag_relation' AND index_name = 'idx_tag_relation_api_tag' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'tag_id,api_id', 'DO 0',
              'CREATE INDEX idx_tag_relation_tag_api ON `tag_relation` (tag_id, api_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'tag_relation' AND index_name = 'idx_tag_relation_tag_api' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'api_path,http_method,rpc_type', 'DO 0',
              'CREATE INDEX idx_api_path_method_rpc ON `api` (api_path, http_method, rpc_type)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'api' AND index_name = 'idx_api_path_method_rpc' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'context_path', 'DO 0',
              'CREATE INDEX idx_api_context ON `api` (context_path)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'api' AND index_name = 'idx_api_context' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'state,date_created', 'DO 0',
              'CREATE INDEX idx_api_state_created ON `api` (state, date_created)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'api' AND index_name = 'idx_api_state_created' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'date_created', 'DO 0',
              'CREATE INDEX idx_api_created ON `api` (date_created)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'api' AND index_name = 'idx_api_created' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'api_id,rule_id', 'DO 0',
              'CREATE INDEX idx_api_rule_api_rule ON `api_rule_relation` (api_id, rule_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'api_rule_relation' AND index_name = 'idx_api_rule_api_rule' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,plugin_id,enabled', 'DO 0',
              'CREATE INDEX idx_ns_plugin_ns_plugin ON `namespace_plugin_rel` (namespace_id, plugin_id, enabled)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'namespace_plugin_rel' AND index_name = 'idx_ns_plugin_ns_plugin' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'proxy_selector_id', 'DO 0',
              'CREATE INDEX idx_discovery_rel_proxy ON `discovery_rel` (proxy_selector_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'discovery_rel' AND index_name = 'idx_discovery_rel_proxy' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'selector_id', 'DO 0',
              'CREATE INDEX idx_discovery_rel_selector ON `discovery_rel` (selector_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'discovery_rel' AND index_name = 'idx_discovery_rel_selector' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'discovery_handler_id', 'DO 0',
              'CREATE INDEX idx_discovery_rel_handler ON `discovery_rel` (discovery_handler_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'discovery_rel' AND index_name = 'idx_discovery_rel_handler' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'discovery_id', 'DO 0',
              'CREATE INDEX idx_discovery_handler_discovery ON `discovery_handler` (discovery_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'discovery_handler' AND index_name = 'idx_discovery_handler_discovery' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,plugin_name', 'DO 0',
              'CREATE INDEX idx_discovery_ns_plugin ON `discovery` (namespace_id, plugin_name)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'discovery' AND index_name = 'idx_discovery_ns_plugin' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id', 'DO 0',
              'CREATE INDEX idx_proxy_selector_ns ON `proxy_selector` (namespace_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'proxy_selector' AND index_name = 'idx_proxy_selector_ns' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'operation_time', 'DO 0',
              'CREATE INDEX idx_operation_log_time ON `operation_record_log` (operation_time)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'operation_record_log' AND index_name = 'idx_operation_log_time' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'operator,operation_time', 'DO 0',
              'CREATE INDEX idx_operation_log_operator_time ON `operation_record_log` (operator, operation_time)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'operation_record_log' AND index_name = 'idx_operation_log_operator_time' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,instance_ip', 'DO 0',
              'CREATE INDEX idx_instance_ns_ip ON `instance_info` (namespace_id, instance_ip)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'instance_info' AND index_name = 'idx_instance_ns_ip' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'api_id', 'DO 0',
              'CREATE INDEX idx_mock_record_api ON `mock_request_record` (api_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'mock_request_record' AND index_name = 'idx_mock_record_api' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'namespace_id,user_id', 'DO 0',
              'CREATE INDEX idx_namespace_user_ns_user ON `namespace_user_rel` (namespace_id, user_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'namespace_user_rel' AND index_name = 'idx_namespace_user_ns_user' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'user_id,namespace_id', 'DO 0',
              'CREATE INDEX idx_namespace_user_user_ns ON `namespace_user_rel` (user_id, namespace_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'namespace_user_rel' AND index_name = 'idx_namespace_user_user_ns' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'user_id,role_id', 'DO 0',
              'CREATE INDEX idx_user_role_user_role ON `user_role` (user_id, role_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'user_role' AND index_name = 'idx_user_role_user_role' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'parent_id', 'DO 0',
              'CREATE INDEX idx_resource_parent ON `resource` (parent_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'resource' AND index_name = 'idx_resource_parent' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- Add the durable last heart beat observation to instance records.
SET @shenyu_ddl = (
    SELECT IF(COUNT(*) = 1, 'DO 0',
              'ALTER TABLE `instance_info` ADD COLUMN `last_heart_beat_time` bigint NOT NULL DEFAULT 0 COMMENT ''last heart beat time''')
    FROM information_schema.columns
    WHERE table_schema = DATABASE() AND table_name = 'instance_info' AND column_name = 'last_heart_beat_time'
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- app auth lifecycle idempotency records (no credential copies stored)
CREATE TABLE IF NOT EXISTS `app_auth_request`  (
  `id` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'primary key id',
  `caller_key` varchar(128) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'immutable caller identity key',
  `namespace_id` varchar(64) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'namespace id',
  `request_id` varchar(64) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'caller generated idempotency request id',
  `request_hash` varchar(64) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NULL DEFAULT NULL COMMENT 'canonical request digest (SHA-256)',
  `auth_id` varchar(255) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NULL DEFAULT NULL COMMENT 'associated app_auth id once created',
  `state` varchar(16) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NOT NULL COMMENT 'CREATED / REVOKED',
  `revoked_reason` varchar(500) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci NULL DEFAULT NULL COMMENT 'revocation reason',
  `date_created` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) COMMENT 'create time',
  `date_updated` timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3) COMMENT 'update time',
  PRIMARY KEY (`id`) USING BTREE
) ENGINE = InnoDB CHARACTER SET = utf8mb4 COLLATE = utf8mb4_unicode_ci ROW_FORMAT = Dynamic COMMENT 'app auth lifecycle idempotency records';
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'caller_key,namespace_id,request_id', 'DO 0',
              'CREATE UNIQUE INDEX uk_app_auth_request ON `app_auth_request` (caller_key, namespace_id, request_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'app_auth_request' AND index_name = 'uk_app_auth_request' AND non_unique = 0
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;
SET @shenyu_ddl = (
    SELECT IF(GROUP_CONCAT(column_name ORDER BY seq_in_index) = 'auth_id', 'DO 0',
              'CREATE INDEX idx_app_auth_request_auth ON `app_auth_request` (auth_id)')
    FROM information_schema.statistics
    WHERE table_schema = DATABASE() AND table_name = 'app_auth_request' AND index_name = 'idx_app_auth_request_auth' AND non_unique = 1
);
PREPARE shenyu_upgrade FROM @shenyu_ddl;
EXECUTE shenyu_upgrade;
DEALLOCATE PREPARE shenyu_upgrade;

-- app auth lifecycle button resources
INSERT INTO `resource` (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116921', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.APPLY', '', '', '', 2, 21, '', 1, 0, 'system:authen:lifecycleApply', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116922', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.RESULT', '', '', '', 2, 22, '', 1, 0, 'system:authen:lifecycleResult', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116923', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REVOKE', '', '', '', 2, 23, '', 1, 0, 'system:authen:lifecycleRevoke', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `resource` (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116924', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REPLACEPATHS', '', '', '', 2, 24, '', 1, 0, 'system:authen:lifecycleReplacePaths', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;

-- grant the lifecycle buttons to the admin role (CI native-sql matrix requires every resource to have an admin permission)
INSERT INTO `permission` VALUES ('1953048313980117951', '1346358560427216896', '1953048313980116921', '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1953048313980117952', '1346358560427216896', '1953048313980116922', '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1953048313980117953', '1346358560427216896', '1953048313980116923', '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
INSERT INTO `permission` VALUES ('1953048313980117954', '1346358560427216896', '1953048313980116924', '2026-10-20 00:00:00', '2026-10-20 00:00:00') ON DUPLICATE KEY UPDATE id = id;
