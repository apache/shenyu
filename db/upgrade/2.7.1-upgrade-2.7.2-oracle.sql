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

-- this file works for Oracle, can not use "`" syntax.
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(plugin(id)) */ INTO plugin (id, name, config, role, sort, enabled, date_created, date_updated) VALUES ('67', 'sensitiveWord', NULL, 'Ai', 197, 0, sysdate, sysdate);
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684609', '67', 'url', 'url', 2, 3, 0, '{"required":"0","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684609');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684610', '67', 'password', 'password', 2, 3, 1, '{"required":"0","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684610');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684611', '67', 'database', 'database', 1, 3, 2, '{"required":"0","defaultValue":"0","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684611');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684612', '67', 'mode', 'mode', 2, 3, 3, '{"required":"0","defaultValue":"standalone","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684612');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684613', '67', 'master', 'master', 2, 3, 4, '{"required":"0","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684613');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684614', '67', 'maxIdle', 'maxIdle', 1, 3, 5, '{"required":"0","defaultValue":"8","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684614');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684615', '67', 'minIdle', 'minIdle', 1, 3, 6, '{"required":"0","defaultValue":"0","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684615');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684616', '67', 'maxActive', 'maxActive', 1, 3, 7, '{"required":"0","defaultValue":"8","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684616');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684617', '67', 'maxWait', 'maxWait', 1, 3, 8, '{"required":"0","defaultValue":"-1","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684617');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684618', '67', 'redisKey', 'redisKey', 2, 2, 0, '{"required":"0","defaultValue":"shenyu:sensitive:words","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684618');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684619', '67', 'refreshIntervalSeconds', 'refreshIntervalSeconds', 1, 2, 1, '{"required":"0","defaultValue":"300","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684619');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684620', '67', 'failClosed', 'failClosed', 3, 2, 2, '{"required":"0","defaultValue":"false","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684620');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684621', '67', 'words', 'words', 2, 2, 3, '{"required":"0","placeholder":"words separated by commas or by new lines","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684621');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1942847622591684622', '67', 'maxBodySize', 'maxBodySize', 1, 2, 4, '{"required":"0","defaultValue":"0","placeholder":"the largest body that is scanned, in bytes, 0 means unlimited","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1942847622591684622');
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116905', '1346775491550474240', 'sensitiveWord', 'sensitiveWord', '/plug/sensitiveWord', 'sensitiveWord', 1, 0, 'pic-center', 0, 0, '', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116906', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:add', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116907', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:query', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116908', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:edit', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116909', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:delete', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116910', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:add', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116911', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:query', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116912', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:edit', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116913', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:delete', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116914', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWord:modify', 1, sysdate, sysdate);
INSERT INTO shenyu_dict (id, type, dict_code, dict_name, dict_value, "desc", sort, enabled, date_created, date_updated)
SELECT '1679002911061737584', 'failClosed', 'FAIL_CLOSED', 'open', 'true', '', 1, 1, sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM shenyu_dict WHERE id = '1679002911061737584');
INSERT INTO shenyu_dict (id, type, dict_code, dict_name, dict_value, "desc", sort, enabled, date_created, date_updated)
SELECT '1679002911061737585', 'failClosed', 'FAIL_CLOSED', 'close', 'false', '', 2, 1, sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM shenyu_dict WHERE id = '1679002911061737585');
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303965', '1346358560427216896', '1953048313980116905', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303966', '1346358560427216896', '1953048313980116906', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303967', '1346358560427216896', '1953048313980116907', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303968', '1346358560427216896', '1953048313980116908', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303969', '1346358560427216896', '1953048313980116909', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303970', '1346358560427216896', '1953048313980116910', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303971', '1346358560427216896', '1953048313980116911', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303972', '1346358560427216896', '1953048313980116912', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303973', '1346358560427216896', '1953048313980116913', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953049887387303974', '1346358560427216896', '1953048313980116914', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(namespace_plugin_rel(id)) */ INTO namespace_plugin_rel (id, namespace_id, plugin_id, config, sort, enabled, date_created, date_updated) VALUES ('1907261515594055681', '649330b6-c2d7-4edc-be8e-8a54df9eb385', '67', NULL, 197, 0, sysdate, sysdate);

-- Agent Gateway: keep upgrade seeds consistent with the fresh-install schema.
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM plugin WHERE id = '68';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(plugin(id)) */ INTO plugin (id, name, config, role, sort, enabled, date_created, date_updated)
        VALUES ('68', 'agentGateway', NULL, 'Ai', 198, 0, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM plugin_handle WHERE id = '1960000000000001000';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(plugin_handle(id)) */ INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
        VALUES ('1960000000000001000', '68', 'trafficType', 'trafficType', 2, 2, 0, '{"required":"1","defaultValue":"LLM","rule":""}', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM plugin_handle WHERE id = '1960000000000001001';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(plugin_handle(id)) */ INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
        VALUES ('1960000000000001001', '68', 'responseRequestId', 'responseRequestId', 3, 2, 1, '{"required":"0","defaultValue":"false","rule":""}', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001010';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001010', '1346775491550474240', 'agentGateway', 'agentGateway', '/plug/agentGateway', 'agentGateway', 1, 0, 'pic-center', 0, 0, '', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001011';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001011', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:add', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001012';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001012', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:query', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001013';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001013', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:edit', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001014';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001014', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:delete', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001015';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001015', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:add', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001016';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001016', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:query', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001017';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001017', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:edit', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001018';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001018', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:delete', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM "resource" WHERE id = '1960000000000001019';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(resource(id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
        VALUES ('1960000000000001019', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGateway:modify', 1, sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001020';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001020', '1346358560427216896', '1960000000000001010', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001021';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001021', '1346358560427216896', '1960000000000001011', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001022';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001022', '1346358560427216896', '1960000000000001012', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001023';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001023', '1346358560427216896', '1960000000000001013', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001024';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001024', '1346358560427216896', '1960000000000001014', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001025';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001025', '1346358560427216896', '1960000000000001015', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001026';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001026', '1346358560427216896', '1960000000000001016', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001027';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001027', '1346358560427216896', '1960000000000001017', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001028';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001028', '1346358560427216896', '1960000000000001018', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM permission WHERE id = '1960000000000001029';
    IF found = 0 THEN
        INSERT INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001029', '1346358560427216896', '1960000000000001019', sysdate, sysdate);
    END IF;
    SELECT COUNT(*) INTO found FROM namespace_plugin_rel WHERE id = '1960000000000001030';
    IF found = 0 THEN
        INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX (namespace_plugin_rel(id)) */ INTO namespace_plugin_rel (id,namespace_id,plugin_id, config, sort, enabled)
        VALUES ('1960000000000001030','649330b6-c2d7-4edc-be8e-8a54df9eb385','68', NULL, 198, 0);
    END IF;
END;
/

-- Retain the smallest existing id for each grant before enforcing uniqueness.
DELETE FROM data_permission duplicate_permission
WHERE EXISTS (
    SELECT 1 FROM data_permission retained_permission
    WHERE duplicate_permission.user_id = retained_permission.user_id
      AND duplicate_permission.data_type = retained_permission.data_type
      AND duplicate_permission.data_id = retained_permission.data_id
      AND duplicate_permission.id > retained_permission.id
);
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_SELECTOR_PLUGIN_ID'
      AND table_name = 'SELECTOR' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_selector_plugin_id on selector (plugin_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_PERMISSION_OBJECT_ID'
      AND table_name = 'PERMISSION' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_permission_object_id on permission (object_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_PERMISSION_RESOURCE_ID'
      AND table_name = 'PERMISSION' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_permission_resource_id on permission (resource_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_RESOURCE_PARENT_ID'
      AND table_name = 'resource' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_resource_parent_id on "resource" (parent_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_USER_ROLE_USER_ID'
      AND table_name = 'USER_ROLE' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_user_role_user_id on user_role (user_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_META_DATA_NAMESPACE_PATH'
      AND table_name = 'META_DATA' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_meta_data_namespace_path on meta_data (namespace_id, path)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_OPERATION_LOG_TIME'
      AND table_name = 'OPERATION_RECORD_LOG' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_operation_log_time on operation_record_log (operation_time)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_OPERATION_LOG_OPER_TIME'
      AND table_name = 'OPERATION_RECORD_LOG' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_operation_log_oper_time on operation_record_log (operator, operation_time)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_DATA_PERMISSION_USER_TYPE'
      AND table_name = 'DATA_PERMISSION' AND status = 'VALID' AND uniqueness = 'UNIQUE';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE UNIQUE INDEX idx_data_permission_user_type ON data_permission (user_id, data_type, data_id)';
    END IF;
END;
/

-- Add the durable last heart beat observation to instance records.
DECLARE
    heartbeat_columns PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO heartbeat_columns FROM user_tab_columns
    WHERE table_name = 'INSTANCE_INFO' AND column_name = 'LAST_HEART_BEAT_TIME';
    IF heartbeat_columns = 0 THEN
        EXECUTE IMMEDIATE 'ALTER TABLE instance_info ADD last_heart_beat_time NUMBER DEFAULT 0 NOT NULL';
    END IF;
END;
/
COMMENT ON COLUMN instance_info.last_heart_beat_time IS 'last heart beat time';

-- app auth lifecycle idempotency records (no credential copies stored)
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'APP_AUTH_REQUEST';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE app_auth_request
        (
            id             VARCHAR2(128) not null,
            caller_key     VARCHAR2(128) not null,
            namespace_id   VARCHAR2(64) not null,
            request_id     VARCHAR2(64) not null,
            request_hash   VARCHAR2(64),
            auth_id        VARCHAR2(255),
            state          VARCHAR2(16) not null,
            revoked_reason VARCHAR2(500),
            date_created   timestamp(3) default SYSDATE not null,
            date_updated   timestamp(3) default SYSDATE not null,
            CONSTRAINT pk_app_auth_request PRIMARY KEY (id),
            CONSTRAINT uk_app_auth_request UNIQUE (caller_key, namespace_id, request_id)
        )';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_APP_AUTH_REQUEST_AUTH'
      AND table_name = 'APP_AUTH_REQUEST' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE INDEX idx_app_auth_request_auth ON app_auth_request (auth_id)';
    END IF;
END;
/

-- app auth lifecycle button resources
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116921', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.APPLY', '', '', '', 2, 21, '', 1, 0, 'system:authen:lifecycleApply', 1, TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'), TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'));
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116922', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.RESULT', '', '', '', 2, 22, '', 1, 0, 'system:authen:lifecycleResult', 1, TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'), TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'));
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116923', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REVOKE', '', '', '', 2, 23, '', 1, 0, 'system:authen:lifecycleRevoke', 1, TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'), TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'));
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116924', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REPLACEPATHS', '', '', '', 2, 24, '', 1, 0, 'system:authen:lifecycleReplacePaths', 1, TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'), TO_DATE('2026-10-20 00:00:00', 'SYYYY-MM-DD HH24:MI:SS'));

-- grant the lifecycle buttons to the admin role (CI native-sql matrix requires every resource to have an admin permission)
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX (permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953048313980117951', '1346358560427216896', '1953048313980116921', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX (permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953048313980117952', '1346358560427216896', '1953048313980116922', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX (permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953048313980117953', '1346358560427216896', '1953048313980116923', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX (permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1953048313980117954', '1346358560427216896', '1953048313980116924', sysdate, sysdate);
