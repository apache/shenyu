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

-- this file works for openGauss.
-- Fresh 2.7.2 databases have logged. Require exactly one spelling on each table.
DO $$
DECLARE
    target_table text;
    log_column text;
BEGIN
    FOREACH target_table IN ARRAY ARRAY['selector', 'rule'] LOOP
        SELECT column_name INTO STRICT log_column FROM information_schema.columns
        WHERE table_schema = 'public' AND table_name = target_table AND column_name IN ('loged', 'logged');
        IF log_column = 'loged' THEN
            EXECUTE format('ALTER TABLE public.%I RENAME COLUMN loged TO logged', target_table);
        END IF;
    END LOOP;
END $$;

-- Allow bounded, versioned AI model routing policies in selector handles.
ALTER TABLE "public"."selector" ALTER COLUMN "handle" TYPE VARCHAR(4000);

-- Move Agent Gateway ahead of the AI governance chain for existing installs.
-- Preserve deliberate custom orders: only the old default sort value changes.
UPDATE "public"."plugin" SET "sort" = 169 WHERE "name" = 'agentGateway' AND "sort" = 198;
UPDATE "public"."namespace_plugin_rel" SET "sort" = 169
WHERE "sort" = 198
  AND "plugin_id" IN (SELECT "id" FROM "public"."plugin" WHERE "name" = 'agentGateway');

-- Stop all Admin writers and back up instance_info before migration.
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
-- Accept the 2.7.2 constraint or the standalone index from an earlier upgrade.
DO $$
BEGIN
    IF NOT EXISTS (
        SELECT 1 FROM pg_index i JOIN pg_class c ON c.oid = i.indexrelid
        WHERE i.indrelid = 'public.instance_info'::regclass AND c.relname = 'uk_instance_info_identity'
          AND i.indisunique AND i.indisvalid AND i.indpred IS NULL AND i.indnatts = 4
          AND pg_get_indexdef(i.indexrelid, 1, true) = 'namespace_id'
          AND pg_get_indexdef(i.indexrelid, 2, true) = 'instance_ip'
          AND pg_get_indexdef(i.indexrelid, 3, true) = 'instance_port'
          AND pg_get_indexdef(i.indexrelid, 4, true) = 'instance_type'
    ) THEN
        CREATE UNIQUE INDEX uk_instance_info_identity ON public.instance_info (namespace_id, instance_ip, instance_port, instance_type);
    END IF;
END $$;

-- Preserve complete API-debug request headers, including long Authorization values.
-- Stop Admin writers and back up mock_request_record before migration.
ALTER TABLE public.mock_request_record ALTER COLUMN header TYPE TEXT;

-- Clarify existing instance states; stored numeric values are unchanged.
COMMENT ON COLUMN "public"."instance_info"."instance_state" IS '0-deleted 1-online 2-offline';

-- Agent Gateway OpenAPI import ownership: Admin-only provenance, never synchronized to gateways.
CREATE TABLE IF NOT EXISTS "public"."agent_gateway_import" (
  "id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "rule_id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "namespace_id" varchar(50) COLLATE "pg_catalog"."default" NOT NULL,
  "manifest" text COLLATE "pg_catalog"."default" NOT NULL,
  "date_created" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone),
  "date_updated" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone),
  PRIMARY KEY ("id")
);
CREATE UNIQUE INDEX IF NOT EXISTS "uk_agent_gateway_import_rule" ON "public"."agent_gateway_import" USING btree ("rule_id");


CREATE TABLE IF NOT EXISTS registration_fencing_target (
    id varchar(128) NOT NULL PRIMARY KEY,
    date_created timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP,
    date_updated timestamp(3) NOT NULL DEFAULT CURRENT_TIMESTAMP,
    domain_id varchar(128) NOT NULL,
    namespace_id varchar(64) NOT NULL,
    selector_id varchar(128) NOT NULL,
    plugin_id varchar(128) NOT NULL,
    protocol varchar(32) NOT NULL,
    host varchar(255) NOT NULL,
    port integer NOT NULL,
    principal_id varchar(128) NOT NULL,
    enabled smallint NOT NULL,
    state varchar(16) NOT NULL,
    generation bigint NOT NULL,
    owner_startup_id varchar(64),
    session_id varchar(128),
    last_sequence bigint NOT NULL,
    last_payload text,
    last_result text,
    last_request_id varchar(64),
    last_request_payload text,
    retired_startups text,
    CONSTRAINT uk_registration_fencing_target_address UNIQUE (selector_id, host, port)
);
CREATE INDEX IF NOT EXISTS idx_registration_fencing_target_address
    ON registration_fencing_target (namespace_id, host, port);
CREATE INDEX IF NOT EXISTS idx_fencing_domain_session
    ON registration_fencing_target (domain_id, session_id);

-- Revoke JWTs issued before a password change or an explicit revocation.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = 'public' AND table_name = 'dashboard_user' AND column_name = 'token_version') THEN
        ALTER TABLE public.dashboard_user ADD COLUMN token_version int4 NOT NULL DEFAULT 0;
    END IF;
END $$;
COMMENT ON COLUMN public.dashboard_user.token_version IS 'token version used to revoke issued JWTs';

-- Add AI Proxy selector fields for vendor-native requests.
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj")
SELECT '1898454000000000001', '50', 'mode', 'mode', 2, 1, 16, '{"required":"0","defaultValue":"converted","placeholder":"converted / passthrough","rule":""}'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1898454000000000001');
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj")
SELECT '1898454000000000002', '50', 'stripPrefix', 'stripPrefix', 2, 1, 17, '{"required":"0","placeholder":"/claude","rule":""}'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1898454000000000002');

-- Add the opt-in rate limiter backend-failure policy selector.
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000001', '4', 'backendFailurePolicy', 'backendFailurePolicy', 3, 2, 5, '{"required":"0","defaultValue":"ALLOW","rule":""}', '2026-10-30 00:00:00', '2026-10-30 00:00:00'
WHERE NOT EXISTS (
    SELECT 1 FROM public.plugin_handle
    WHERE id = '1890000000000000001' AND plugin_id = '4' AND field = 'backendFailurePolicy' AND type = 2
);
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000041', '10', 'paramFlowEnable', 'Parameter flow enable (0 or 1)', 1, 2, 20, '{"required":"0","defaultValue":"0","rule":"/^[01]$/"}', '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1890000000000000041');
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000042', '10', 'paramFlowSource', 'Parameter source', 3, 2, 21, '{"required":"0","defaultValue":"HEADER","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1890000000000000042');
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000043', '10', 'paramFlowKey', 'Header or exchange attribute name', 2, 2, 22, '{"required":"0","defaultValue":"","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1890000000000000043');
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000044', '10', 'paramFlowMissingKeyPolicy', 'Missing parameter policy', 3, 2, 23, '{"required":"0","defaultValue":"SHARED_BUCKET","rule":""}', '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1890000000000000044');
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000002', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_ALLOW', 'ALLOW', 'ALLOW', 'Allow requests when the Redis backend fails', 0, 1, '2026-10-30 00:00:00', '2026-10-30 00:00:00'
WHERE NOT EXISTS (
    SELECT 1 FROM public.shenyu_dict
    WHERE id = '1890000000000000002' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_ALLOW'
);
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000003', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_REJECT', 'REJECT', 'REJECT', 'Reject requests when the Redis backend fails', 1, 1, '2026-10-30 00:00:00', '2026-10-30 00:00:00'
WHERE NOT EXISTS (
    SELECT 1 FROM public.shenyu_dict
    WHERE id = '1890000000000000003' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_REJECT'
);
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000045', 'paramFlowSource', 'PARAM_FLOW_SOURCE_HEADER', 'HEADER', 'HEADER', 'Read the parameter from a request header', 0, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1890000000000000045');
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000046', 'paramFlowSource', 'PARAM_FLOW_SOURCE_EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'Read the parameter from an exchange attribute', 1, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1890000000000000046');
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000047', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SHARED_BUCKET', 'SHARED_BUCKET', 'SHARED_BUCKET', 'Apply a shared quota to missing values', 0, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1890000000000000047');
INSERT INTO "public"."shenyu_dict" ("id", "type", "dict_code", "dict_name", "dict_value", "desc", "sort", "enabled", "date_created", "date_updated")
SELECT '1890000000000000048', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SKIP', 'SKIP', 'SKIP', 'Skip parameter flow control for missing values', 1, 1, '2026-11-26 00:00:00', '2026-11-26 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.shenyu_dict WHERE id = '1890000000000000048');

-- AI request id plugin: one logical request id shared by AI governance and upstream attempts.
INSERT INTO "public"."plugin" SELECT '71', 'aiRequestId', NULL, 'Ai', 168, 0, '2026-11-10 00:00:00', '2026-11-10 00:00:00', NULL
WHERE NOT EXISTS (SELECT 1 FROM public.plugin WHERE id = '71');
INSERT INTO "public"."plugin_handle" SELECT '1960000000000001070', '71', 'responseHeaderEnabled', 'responseHeaderEnabled', 3, 2, 0, '{"required":"0","defaultValue":"true","rule":""}', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1960000000000001070');
INSERT INTO "public"."namespace_plugin_rel" SELECT '1960000000000001071','649330b6-c2d7-4edc-be8e-8a54df9eb385','71', NULL, 168, 0, '2026-11-10 00:00:00.000', '2026-11-10 00:00:00.000'
WHERE NOT EXISTS (SELECT 1 FROM public.namespace_plugin_rel WHERE id = '1960000000000001071');
INSERT INTO "public"."resource" SELECT '1960000000000001072', '1346775491550474240', 'aiRequestId', 'aiRequestId', '/plug/aiRequestId', 'aiRequestId', 1, 0, 'pic-center', 0, 0, '', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001072');
INSERT INTO "public"."resource" SELECT '1960000000000001073', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:add', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001073');
INSERT INTO "public"."resource" SELECT '1960000000000001074', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:query', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001074');
INSERT INTO "public"."resource" SELECT '1960000000000001075', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:edit', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001075');
INSERT INTO "public"."resource" SELECT '1960000000000001076', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:delete', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001076');
INSERT INTO "public"."resource" SELECT '1960000000000001077', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:add', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001077');
INSERT INTO "public"."resource" SELECT '1960000000000001078', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:query', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001078');
INSERT INTO "public"."resource" SELECT '1960000000000001079', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:edit', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001079');
INSERT INTO "public"."resource" SELECT '1960000000000001080', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:delete', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001080');
INSERT INTO "public"."resource" SELECT '1960000000000001081', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestId:modify', 1, '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.resource WHERE id = '1960000000000001081');
INSERT INTO "public"."permission" SELECT '1960000000000001082', '1346358560427216896', '1960000000000001072', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001082');
INSERT INTO "public"."permission" SELECT '1960000000000001083', '1346358560427216896', '1960000000000001073', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001083');
INSERT INTO "public"."permission" SELECT '1960000000000001084', '1346358560427216896', '1960000000000001074', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001084');
INSERT INTO "public"."permission" SELECT '1960000000000001085', '1346358560427216896', '1960000000000001075', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001085');
INSERT INTO "public"."permission" SELECT '1960000000000001086', '1346358560427216896', '1960000000000001076', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001086');
INSERT INTO "public"."permission" SELECT '1960000000000001087', '1346358560427216896', '1960000000000001077', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001087');
INSERT INTO "public"."permission" SELECT '1960000000000001088', '1346358560427216896', '1960000000000001078', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001088');
INSERT INTO "public"."permission" SELECT '1960000000000001089', '1346358560427216896', '1960000000000001079', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001089');
INSERT INTO "public"."permission" SELECT '1960000000000001090', '1346358560427216896', '1960000000000001080', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001090');
INSERT INTO "public"."permission" SELECT '1960000000000001091', '1346358560427216896', '1960000000000001081', '2026-11-10 00:00:00', '2026-11-10 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.permission WHERE id = '1960000000000001091');

-- Namespace-scoped role bindings. user_role keeps the global bindings.
CREATE TABLE IF NOT EXISTS "public"."namespace_user_role" (
  "id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "namespace_id" varchar(50) COLLATE "pg_catalog"."default" NOT NULL,
  "user_id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "role_id" varchar(128) COLLATE "pg_catalog"."default" NOT NULL,
  "date_created" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone),
  "date_updated" timestamp(6) NOT NULL DEFAULT timezone('UTC-8'::text, (now())::timestamp(0) without time zone),
  CONSTRAINT "namespace_user_role_pkey" PRIMARY KEY ("id")
);
COMMENT ON COLUMN "public"."namespace_user_role"."id" IS 'primary key id';
COMMENT ON COLUMN "public"."namespace_user_role"."namespace_id" IS 'namespace_id';
COMMENT ON COLUMN "public"."namespace_user_role"."user_id" IS 'user primary key';
COMMENT ON COLUMN "public"."namespace_user_role"."role_id" IS 'role primary key';
COMMENT ON COLUMN "public"."namespace_user_role"."date_created" IS 'create time';
COMMENT ON COLUMN "public"."namespace_user_role"."date_updated" IS 'update time';
COMMENT ON TABLE "public"."namespace_user_role" IS 'namespace user and role bind table';
CREATE UNIQUE INDEX IF NOT EXISTS "uk_namespace_user_role_ns_user_role" ON "public"."namespace_user_role" USING btree ("namespace_id", "user_id", "role_id");
CREATE INDEX IF NOT EXISTS "idx_namespace_user_role_user_ns" ON "public"."namespace_user_role" USING btree ("user_id", "namespace_id");

-- Optional Divide response-body idle interval in milliseconds.
INSERT INTO "public"."plugin_handle" ("id", "plugin_id", "field", "label", "data_type", "type", "sort", "ext_obj", "date_created", "date_updated")
SELECT '1890000000000000004', '5', 'streamIdleTimeout', 'streamIdleTimeout (ms)', 1, 2, 5, '{"required":"0","rule":""}', '2026-11-24 00:00:00', '2026-11-24 00:00:00'
WHERE NOT EXISTS (SELECT 1 FROM public.plugin_handle WHERE id = '1890000000000000004');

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
    payload TEXT NOT NULL,
    PRIMARY KEY (namespace_id, revision)
);

CREATE TABLE IF NOT EXISTS rewrite_revision_target (
    namespace_id VARCHAR(50) NOT NULL,
    target_id VARCHAR(128) NOT NULL,
    revision BIGINT NOT NULL,
    PRIMARY KEY (namespace_id, target_id)
);

-- Stop all Admin instances before upgrading. Spring Integration 7 stores the expiry in UTC.
-- Only backfill missing deadlines. A retry must preserve existing leases.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = 'public' AND table_name = 'shenyu_lock' AND column_name = 'expired_after') THEN
        ALTER TABLE "public"."shenyu_lock" ADD COLUMN "expired_after" TIMESTAMP;
    END IF;
END $$;
UPDATE "public"."shenyu_lock" SET "expired_after" = TIMESTAMP '1970-01-01 00:00:00' WHERE "expired_after" IS NULL;
ALTER TABLE "public"."shenyu_lock" ALTER COLUMN "expired_after" SET NOT NULL;
