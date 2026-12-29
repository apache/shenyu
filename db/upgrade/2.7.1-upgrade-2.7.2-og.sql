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

-- this file works for og.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM public.plugin WHERE id = '67') THEN
        INSERT INTO "public"."plugin" VALUES ('67', 'sensitiveWord', NULL, 'Ai', 197, 0, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000', NULL);
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684609') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684609', '67', 'url', 'url', 2, 3, 0, '{"required":"0","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684610') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684610', '67', 'password', 'password', 2, 3, 1, '{"required":"0","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684611') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684611', '67', 'database', 'database', 1, 3, 2, '{"required":"0","defaultValue":"0","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684612') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684612', '67', 'mode', 'mode', 2, 3, 3, '{"required":"0","defaultValue":"standalone","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684613') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684613', '67', 'master', 'master', 2, 3, 4, '{"required":"0","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684614') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684614', '67', 'maxIdle', 'maxIdle', 1, 3, 5, '{"required":"0","defaultValue":"8","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684615') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684615', '67', 'minIdle', 'minIdle', 1, 3, 6, '{"required":"0","defaultValue":"0","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684616') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684616', '67', 'maxActive', 'maxActive', 1, 3, 7, '{"required":"0","defaultValue":"8","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684617') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684617', '67', 'maxWait', 'maxWait', 1, 3, 8, '{"required":"0","defaultValue":"-1","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684618') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684618', '67', 'redisKey', 'redisKey', 2, 2, 0, '{"required":"0","defaultValue":"shenyu:sensitive:words","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684619') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684619', '67', 'refreshIntervalSeconds', 'refreshIntervalSeconds', 1, 2, 1, '{"required":"0","defaultValue":"300","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684620') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684620', '67', 'failClosed', 'failClosed', 3, 2, 2, '{"required":"0","defaultValue":"false","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684621') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684621', '67', 'words', 'words', 2, 2, 3, '{"required":"0","placeholder":"words separated by commas or by new lines","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1942847622591684622') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1942847622591684622', '67', 'maxBodySize', 'maxBodySize', 1, 2, 4, '{"required":"0","defaultValue":"0","placeholder":"the largest body that is scanned, in bytes, 0 means unlimited","rule":""}', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116905') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116905', '1346775491550474240', 'sensitiveWord', 'sensitiveWord', '/plug/sensitiveWord', 'sensitiveWord', 1, 0, 'pic-center', 0, 0, '', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116906') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116906', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:add', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116907') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116907', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:query', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116908') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116908', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:edit', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116909') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116909', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordSelector:delete', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116910') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116910', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:add', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116911') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116911', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:query', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116912') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116912', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:edit', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116913') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116913', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWordRule:delete', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116914') THEN
        INSERT INTO "public"."resource" VALUES ('1953048313980116914', '1953048313980116905', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:sensitiveWord:modify', 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1679002911061737584') THEN
        INSERT INTO "public"."shenyu_dict" VALUES ('1679002911061737584', 'failClosed', 'FAIL_CLOSED', 'open', 'true', '', 1, 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1679002911061737585') THEN
        INSERT INTO "public"."shenyu_dict" VALUES ('1679002911061737585', 'failClosed', 'FAIL_CLOSED', 'close', 'false', '', 2, 1, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303965') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303965', '1346358560427216896', '1953048313980116905', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303966') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303966', '1346358560427216896', '1953048313980116906', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303967') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303967', '1346358560427216896', '1953048313980116907', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303968') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303968', '1346358560427216896', '1953048313980116908', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303969') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303969', '1346358560427216896', '1953048313980116909', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303970') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303970', '1346358560427216896', '1953048313980116910', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303971') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303971', '1346358560427216896', '1953048313980116911', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303972') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303972', '1346358560427216896', '1953048313980116912', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303973') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303973', '1346358560427216896', '1953048313980116913', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953049887387303974') THEN
        INSERT INTO "public"."permission" VALUES ('1953049887387303974', '1346358560427216896', '1953048313980116914', '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.namespace_plugin_rel WHERE id = '1907261515594055681') THEN
        INSERT INTO "public"."namespace_plugin_rel" VALUES ('1907261515594055681', '649330b6-c2d7-4edc-be8e-8a54df9eb385', '67', NULL, 197, 0, '2026-09-21 00:00:00.000', '2026-09-21 00:00:00.000');
    END IF;
END $$;

-- add indexes to speed up the admin plugin snapshot and permission queries
CREATE INDEX IF NOT EXISTS "idx_selector_plugin_id" ON "public"."selector" USING btree ("plugin_id");
CREATE INDEX IF NOT EXISTS "idx_permission_object_id" ON "public"."permission" USING btree ("object_id");
CREATE INDEX IF NOT EXISTS "idx_permission_resource_id" ON "public"."permission" USING btree ("resource_id");
CREATE INDEX IF NOT EXISTS "idx_resource_parent_id" ON "public"."resource" USING btree ("parent_id");
CREATE INDEX IF NOT EXISTS "idx_user_role_user_id" ON "public"."user_role" USING btree ("user_id");

-- Agent Gateway: keep upgrade seeds consistent with the fresh-install schema.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM public.plugin WHERE id = '68') THEN
        INSERT INTO "public"."plugin" VALUES ('68', 'agentGateway', NULL, 'Ai', 198, 0, '2026-09-19 00:00:00', '2026-09-19 00:00:00', NULL);
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1960000000000001000') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1960000000000001000', '68', 'trafficType', 'trafficType', 2, 2, 0, '{"required":"1","defaultValue":"LLM","rule":""}', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1960000000000001001') THEN
        INSERT INTO "public"."plugin_handle" VALUES ('1960000000000001001', '68', 'responseRequestId', 'responseRequestId', 3, 2, 1, '{"required":"0","defaultValue":"false","rule":""}', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001010') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001010', '1346775491550474240', 'agentGateway', 'agentGateway', '/plug/agentGateway', 'agentGateway', 1, 0, 'pic-center', 0, 0, '', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001011') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001011', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:add', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001012') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001012', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:query', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001013') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001013', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:edit', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001014') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001014', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewaySelector:delete', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001015') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001015', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:add', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001016') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001016', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:query', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001017') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001017', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:edit', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001018') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001018', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGatewayRule:delete', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001019') THEN
        INSERT INTO "public"."resource" VALUES ('1960000000000001019', '1960000000000001010', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:agentGateway:modify', 1, '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001020') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001020', '1346358560427216896', '1960000000000001010', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001021') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001021', '1346358560427216896', '1960000000000001011', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001022') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001022', '1346358560427216896', '1960000000000001012', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001023') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001023', '1346358560427216896', '1960000000000001013', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001024') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001024', '1346358560427216896', '1960000000000001014', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001025') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001025', '1346358560427216896', '1960000000000001015', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001026') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001026', '1346358560427216896', '1960000000000001016', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001027') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001027', '1346358560427216896', '1960000000000001017', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001028') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001028', '1346358560427216896', '1960000000000001018', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001029') THEN
        INSERT INTO "public"."permission" VALUES ('1960000000000001029', '1346358560427216896', '1960000000000001019', '2026-09-19 00:00:00', '2026-09-19 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.namespace_plugin_rel WHERE id = '1960000000000001030') THEN
        INSERT INTO "public"."namespace_plugin_rel" VALUES ('1960000000000001030','649330b6-c2d7-4edc-be8e-8a54df9eb385','68', NULL, 198, 0, '2026-09-19 00:00:00.000', '2026-09-19 00:00:00.000');
    END IF;
END $$;
-- add index to speed up the meta data path uniqueness check
CREATE INDEX IF NOT EXISTS "idx_meta_data_namespace_path" ON "public"."meta_data" USING btree ("namespace_id","path");
CREATE INDEX IF NOT EXISTS "idx_operation_log_time" ON "public"."operation_record_log" USING btree ("operation_time");
CREATE INDEX IF NOT EXISTS "idx_operation_log_operator_time" ON "public"."operation_record_log" USING btree ("operator","operation_time");

-- Retain the smallest existing id for each grant before enforcing uniqueness.
DELETE FROM data_permission duplicate_permission
USING data_permission retained_permission
WHERE duplicate_permission.user_id = retained_permission.user_id
  AND duplicate_permission.data_type = retained_permission.data_type
  AND duplicate_permission.data_id = retained_permission.data_id
  AND duplicate_permission.id > retained_permission.id;
CREATE UNIQUE INDEX IF NOT EXISTS "idx_data_permission_user_type" ON "public"."data_permission" USING btree ("user_id", "data_type", "data_id");

-- Add the durable last heart beat observation to instance records.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = 'public' AND table_name = 'instance_info' AND column_name = 'last_heart_beat_time') THEN
        ALTER TABLE "public"."instance_info" ADD COLUMN "last_heart_beat_time" int8 NOT NULL DEFAULT 0;
    END IF;
END $$;
COMMENT ON COLUMN "public"."instance_info"."last_heart_beat_time" IS 'last heart beat time';

-- app auth lifecycle idempotency records (no credential copies stored)
CREATE TABLE IF NOT EXISTS "public"."app_auth_request" (
  "id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "caller_key" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "namespace_id" varchar(64) COLLATE "pg_catalog"."default" NOT NULL,
  "request_id" varchar(64) COLLATE "pg_catalog"."default" NOT NULL,
  "request_hash" varchar(64) COLLATE "pg_catalog"."default",
  "auth_id" varchar(255) COLLATE "pg_catalog"."default",
  "state" varchar(16) COLLATE "pg_catalog"."default" NOT NULL,
  "revoked_reason" varchar(500) COLLATE "pg_catalog"."default",
  "date_created" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone),
  "date_updated" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone)
)
;
CREATE UNIQUE INDEX IF NOT EXISTS "uk_app_auth_request" ON "public"."app_auth_request" USING btree ("caller_key", "namespace_id", "request_id");
CREATE INDEX IF NOT EXISTS "idx_app_auth_request_auth" ON "public"."app_auth_request" USING btree ("auth_id");

-- app auth lifecycle button resources
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116921') THEN
        INSERT INTO "public"."resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116921', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.APPLY', '', '', '', 2, 21, '', 1, 0, 'system:authen:lifecycleApply', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116922') THEN
        INSERT INTO "public"."resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116922', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.RESULT', '', '', '', 2, 22, '', 1, 0, 'system:authen:lifecycleResult', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116923') THEN
        INSERT INTO "public"."resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116923', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REVOKE', '', '', '', 2, 23, '', 1, 0, 'system:authen:lifecycleRevoke', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1953048313980116924') THEN
        INSERT INTO "public"."resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated) VALUES ('1953048313980116924', '1346777766301888512', 'SHENYU.BUTTON.AUTHEN.LIFECYCLE.REPLACEPATHS', '', '', '', 2, 24, '', 1, 0, 'system:authen:lifecycleReplacePaths', 1, '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
END $$;

-- grant the lifecycle buttons to the admin role (CI native-sql matrix requires every resource to have an admin permission)
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953048313980117951') THEN
        INSERT INTO "public"."permission" VALUES ('1953048313980117951', '1346358560427216896', '1953048313980116921', '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953048313980117952') THEN
        INSERT INTO "public"."permission" VALUES ('1953048313980117952', '1346358560427216896', '1953048313980116922', '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953048313980117953') THEN
        INSERT INTO "public"."permission" VALUES ('1953048313980117953', '1346358560427216896', '1953048313980116923', '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1953048313980117954') THEN
        INSERT INTO "public"."permission" VALUES ('1953048313980117954', '1346358560427216896', '1953048313980116924', '2026-10-20 00:00:00', '2026-10-20 00:00:00');
    END IF;
END $$;
