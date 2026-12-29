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

-- this file works for Oracle.
-- Fresh 2.7.2 schemas already use logged. Upgrades from 2.7.1 still use loged.
DECLARE
    log_column user_tab_columns.column_name%TYPE;
BEGIN
    FOR t IN (SELECT 'SELECTOR' AS table_name FROM dual UNION ALL SELECT 'RULE' FROM dual) LOOP
        SELECT column_name INTO log_column FROM user_tab_columns
        WHERE table_name = t.table_name AND column_name IN ('LOGED', 'LOGGED');
        IF log_column = 'LOGED' THEN
            EXECUTE IMMEDIATE 'ALTER TABLE ' || t.table_name || ' RENAME COLUMN loged TO logged';
        END IF;
    END LOOP;
END;
/

-- Allow bounded, versioned AI model routing policies in selector handles.
ALTER TABLE selector MODIFY (handle VARCHAR2(4000 BYTE));

-- Move Agent Gateway ahead of the AI governance chain for existing installs.
-- Preserve deliberate custom orders: only the old default sort value changes.
UPDATE plugin SET sort = 169 WHERE name = 'agentGateway' AND sort = 198;
UPDATE namespace_plugin_rel SET sort = 169
WHERE sort = 198
  AND plugin_id IN (SELECT id FROM plugin WHERE name = 'agentGateway');

-- Stop all Admin writers and back up instance_info before this migration.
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
-- The release schema already enforces this key with a unique constraint.
DECLARE
    identity_indexes PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO identity_indexes FROM user_indexes i
    WHERE i.table_name = 'INSTANCE_INFO' AND i.uniqueness = 'UNIQUE' AND i.status = 'VALID'
      AND (SELECT LISTAGG(c.column_name, ',') WITHIN GROUP (ORDER BY c.column_position)
           FROM user_ind_columns c WHERE c.index_name = i.index_name)
          = 'NAMESPACE_ID,INSTANCE_IP,INSTANCE_PORT,INSTANCE_TYPE';
    IF identity_indexes = 0 THEN
        EXECUTE IMMEDIATE 'CREATE UNIQUE INDEX uk_instance_info_identity ON instance_info (namespace_id, instance_ip, instance_port, instance_type)';
    END IF;
END;
/

-- Preserve complete API-debug request headers, including long Authorization values.
-- Stop Admin writers and back up mock_request_record before the migration.
DECLARE
    header_type user_tab_columns.data_type%TYPE;
BEGIN
    SELECT data_type INTO header_type FROM user_tab_columns
    WHERE table_name = 'MOCK_REQUEST_RECORD' AND column_name = 'HEADER';
    IF header_type <> 'CLOB' THEN
        EXECUTE IMMEDIATE 'ALTER TABLE mock_request_record ADD header_clob CLOB';
        EXECUTE IMMEDIATE 'UPDATE mock_request_record SET header_clob = COALESCE(TO_CLOB(header), EMPTY_CLOB())';
        EXECUTE IMMEDIATE 'ALTER TABLE mock_request_record DROP COLUMN header';
        EXECUTE IMMEDIATE 'ALTER TABLE mock_request_record RENAME COLUMN header_clob TO header';
        EXECUTE IMMEDIATE 'ALTER TABLE mock_request_record MODIFY header DEFAULT EMPTY_CLOB() NOT NULL';
    END IF;
END;
/
COMMENT ON COLUMN mock_request_record.header IS 'the request param in header';

-- Clarify existing instance states; stored numeric values are unchanged.
COMMENT ON COLUMN instance_info.instance_state IS '0-deleted 1-online 2-offline';

-- Agent Gateway OpenAPI import ownership: Admin-only provenance, never synchronized to gateways.
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'AGENT_GATEWAY_IMPORT';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE agent_gateway_import
        (
            id             VARCHAR2(128) not null,
            rule_id        VARCHAR2(128) not null,
            namespace_id   VARCHAR2(50) not null,
            manifest       CLOB not null,
            date_created   timestamp(3) default SYSDATE not null,
            date_updated   timestamp(3) default SYSDATE not null,
            CONSTRAINT pk_agent_gateway_import PRIMARY KEY (id),
            CONSTRAINT uk_agent_gateway_import_rule UNIQUE (rule_id)
        )';
    END IF;
END;
/

-- Registration fencing and its indexes ship together on fresh 2.7.2 installations.
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'REGISTRATION_FENCING_TARGET';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE registration_fencing_target (
            id varchar2(128) NOT NULL,
            date_created timestamp(3) DEFAULT SYSTIMESTAMP NOT NULL,
            date_updated timestamp(3) DEFAULT SYSTIMESTAMP NOT NULL,
            domain_id varchar2(128) NOT NULL,
            namespace_id varchar2(64) NOT NULL,
            selector_id varchar2(128) NOT NULL,
            plugin_id varchar2(128) NOT NULL,
            protocol varchar2(32) NOT NULL,
            host varchar2(255) NOT NULL,
            port number(10) NOT NULL,
            principal_id varchar2(128) NOT NULL,
            enabled number(3) NOT NULL,
            state varchar2(16) NOT NULL,
            generation number(19) NOT NULL,
            owner_startup_id varchar2(64),
            session_id varchar2(128),
            last_sequence number(19) NOT NULL,
            last_payload clob,
            last_result clob,
            last_request_id varchar2(64),
            last_request_payload clob,
            retired_startups clob,
            CONSTRAINT registration_fencing_target_pk PRIMARY KEY (id),
            CONSTRAINT uk_registration_fencing_target_address UNIQUE (selector_id, host, port)
        )';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_REGISTRATION_FENCING_TARGET_ADDRESS'
      AND table_name = 'REGISTRATION_FENCING_TARGET' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE INDEX idx_registration_fencing_target_address ON registration_fencing_target (namespace_id, host, port)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_FENCING_DOMAIN_SESSION'
      AND table_name = 'REGISTRATION_FENCING_TARGET' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE INDEX idx_fencing_domain_session ON registration_fencing_target (domain_id, session_id)';
    END IF;
END;
/

-- Revoke JWTs issued before a password change or an explicit revocation.
DECLARE
    token_columns PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO token_columns FROM user_tab_columns
    WHERE table_name = 'DASHBOARD_USER' AND column_name = 'TOKEN_VERSION';
    IF token_columns = 0 THEN
        EXECUTE IMMEDIATE 'ALTER TABLE dashboard_user ADD token_version NUMBER(10) DEFAULT 0 NOT NULL';
    END IF;
END;
/
COMMENT ON COLUMN dashboard_user.token_version IS 'token version used to revoke issued JWTs';

-- Add AI Proxy selector fields for vendor-native requests.
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj)
SELECT '1898454000000000001', '50', 'mode', 'mode', 2, 1, 16, '{"required":"0","defaultValue":"converted","placeholder":"converted / passthrough","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1898454000000000001');
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj)
SELECT '1898454000000000002', '50', 'stripPrefix', 'stripPrefix', 2, 1, 17, '{"required":"0","placeholder":"/claude","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1898454000000000002');
-- Only relax each shipped selector field if it still has its original metadata.
UPDATE plugin_handle SET ext_obj = REPLACE(ext_obj, '"required":"1"', '"required":"0"')
WHERE plugin_id = '50' AND type = 1 AND (
  (id = '1722804548510507041' AND field = 'provider'
    AND DBMS_LOB.COMPARE(ext_obj, TO_CLOB('{"required":"1","defaultValue":"OpenAI","placeholder":"provider","rule":""}')) = 0)
  OR ((id, field) IN (('1722804548510507043', 'model'), ('1722804548510507044', 'apiKey'))
    AND DBMS_LOB.COMPARE(ext_obj, TO_CLOB('{"required":"1","rule":""}')) = 0));

-- Add the opt-in rate limiter backend-failure policy selector.
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000001', '4', 'backendFailurePolicy', 'backendFailurePolicy', 3, 2, 5, '{"required":"0","defaultValue":"ALLOW","rule":""}'
FROM dual WHERE NOT EXISTS (
    SELECT 1 FROM plugin_handle
    WHERE id = '1890000000000000001' AND plugin_id = '4' AND field = 'backendFailurePolicy' AND type = 2
);
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000041', '10', 'paramFlowEnable', 'Parameter flow enable (0 or 1)', 1, 2, 20, '{"required":"0","defaultValue":"0","rule":"/^[01]$/"}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1890000000000000041');
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000042', '10', 'paramFlowSource', 'Parameter source', 3, 2, 21, '{"required":"0","defaultValue":"HEADER","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1890000000000000042');
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000043', '10', 'paramFlowKey', 'Header or exchange attribute name', 2, 2, 22, '{"required":"0","defaultValue":"","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1890000000000000043');
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000044', '10', 'paramFlowMissingKeyPolicy', 'Missing parameter policy', 3, 2, 23, '{"required":"0","defaultValue":"SHARED_BUCKET","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1890000000000000044');
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000002', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_ALLOW', 'ALLOW', 'ALLOW', 'Allow requests when the Redis backend fails', 0, 1
FROM dual WHERE NOT EXISTS (
    SELECT 1 FROM shenyu_dict
    WHERE id = '1890000000000000002' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_ALLOW'
);
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000003', 'backendFailurePolicy', 'BACKEND_FAILURE_POLICY_REJECT', 'REJECT', 'REJECT', 'Reject requests when the Redis backend fails', 1, 1
FROM dual WHERE NOT EXISTS (
    SELECT 1 FROM shenyu_dict
    WHERE id = '1890000000000000003' AND type = 'backendFailurePolicy' AND dict_code = 'BACKEND_FAILURE_POLICY_REJECT'
);
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000045', 'paramFlowSource', 'PARAM_FLOW_SOURCE_HEADER', 'HEADER', 'HEADER', 'Read the parameter from a request header', 0, 1
FROM dual WHERE NOT EXISTS (SELECT 1 FROM SHENYU_DICT WHERE id = '1890000000000000045');
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000046', 'paramFlowSource', 'PARAM_FLOW_SOURCE_EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'EXCHANGE_ATTRIBUTE', 'Read the parameter from an exchange attribute', 1, 1
FROM dual WHERE NOT EXISTS (SELECT 1 FROM SHENYU_DICT WHERE id = '1890000000000000046');
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000047', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SHARED_BUCKET', 'SHARED_BUCKET', 'SHARED_BUCKET', 'Apply a shared quota to missing values', 0, 1
FROM dual WHERE NOT EXISTS (SELECT 1 FROM SHENYU_DICT WHERE id = '1890000000000000047');
INSERT INTO SHENYU_DICT (ID, TYPE, DICT_CODE, DICT_NAME, DICT_VALUE, "desc", SORT, ENABLED)
SELECT '1890000000000000048', 'paramFlowMissingKeyPolicy', 'PARAM_FLOW_MISSING_KEY_SKIP', 'SKIP', 'SKIP', 'Skip parameter flow control for missing values', 1, 1
FROM dual WHERE NOT EXISTS (SELECT 1 FROM SHENYU_DICT WHERE id = '1890000000000000048');

-- AI request id plugin: one logical request id shared by AI governance and upstream attempts.
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(plugin(id)) */ INTO plugin (id, name, config, role, sort, enabled, date_created, date_updated)
VALUES ('71', 'aiRequestId', NULL, 'Ai', 168, 0, sysdate, sysdate);
INSERT INTO plugin_handle (id, plugin_id, field, label, data_type, type, sort, ext_obj, date_created, date_updated)
SELECT '1960000000000001070', '71', 'responseHeaderEnabled', 'responseHeaderEnabled', 3, 2, 0, '{"required":"0","defaultValue":"true","rule":""}', sysdate, sysdate
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1960000000000001070');
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(namespace_plugin_rel(id)) */ INTO namespace_plugin_rel (id, namespace_id, plugin_id, config, sort, enabled, date_created, date_updated)
VALUES ('1960000000000001071', '649330b6-c2d7-4edc-be8e-8a54df9eb385', '71', NULL, 168, 0, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001072', '1346775491550474240', 'aiRequestId', 'aiRequestId', '/plug/aiRequestId', 'aiRequestId', 1, 0, 'pic-center', 0, 0, '', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001073', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:add', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001074', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:query', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001075', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:edit', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001076', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SELECTOR.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdSelector:delete', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001077', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.ADD', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:add', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001078', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.QUERY', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:query', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001079', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.EDIT', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:edit', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001080', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.RULE.DELETE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestIdRule:delete', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX("resource" (id)) */ INTO "resource" (id, parent_id, title, name, url, component, resource_type, sort, icon, is_leaf, is_route, perms, status, date_created, date_updated)
VALUES ('1960000000000001081', '1960000000000001072', 'SHENYU.BUTTON.PLUGIN.SYNCHRONIZE', '', '', '', 2, 0, '', 1, 0, 'plugin:aiRequestId:modify', 1, sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001082', '1346358560427216896', '1960000000000001072', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001083', '1346358560427216896', '1960000000000001073', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001084', '1346358560427216896', '1960000000000001074', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001085', '1346358560427216896', '1960000000000001075', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001086', '1346358560427216896', '1960000000000001076', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001087', '1346358560427216896', '1960000000000001077', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001088', '1346358560427216896', '1960000000000001078', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001089', '1346358560427216896', '1960000000000001079', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001090', '1346358560427216896', '1960000000000001080', sysdate, sysdate);
INSERT /*+ IGNORE_ROW_ON_DUPKEY_INDEX(permission(id)) */ INTO permission (id, object_id, resource_id, date_created, date_updated) VALUES ('1960000000000001091', '1346358560427216896', '1960000000000001081', sysdate, sysdate);

-- Namespace-scoped role bindings. user_role keeps the global bindings.
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'NAMESPACE_USER_ROLE';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create table namespace_user_role
        (
            id           VARCHAR2(128) not null,
            namespace_id VARCHAR2(50) not null,
            user_id      VARCHAR2(128) not null,
            role_id      VARCHAR2(128) not null,
            date_created timestamp(3) default SYSDATE not null,
            date_updated timestamp(3) default SYSDATE not null,
            PRIMARY KEY (id)
        )';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'UK_NAMESPACE_USER_ROLE_NS_USER_ROLE'
      AND table_name = 'NAMESPACE_USER_ROLE' AND status = 'VALID' AND uniqueness = 'UNIQUE';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE UNIQUE INDEX uk_namespace_user_role_ns_user_role ON namespace_user_role (namespace_id, user_id, role_id)';
    END IF;
    SELECT COUNT(*) INTO found FROM user_indexes WHERE index_name = 'IDX_NAMESPACE_USER_ROLE_USER_NS'
      AND table_name = 'NAMESPACE_USER_ROLE' AND status = 'VALID';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'create index idx_namespace_user_role_user_ns on namespace_user_role (user_id, namespace_id)';
    END IF;
END;
/
comment on table NAMESPACE_USER_ROLE
  is 'namespace user and role bind table';
comment on column NAMESPACE_USER_ROLE.id
  is 'primary key id';
comment on column NAMESPACE_USER_ROLE.namespace_id
  is 'namespace_id';
comment on column NAMESPACE_USER_ROLE.user_id
  is 'user primary key';
comment on column NAMESPACE_USER_ROLE.role_id
  is 'role primary key';
comment on column NAMESPACE_USER_ROLE.date_created
  is 'create time';
comment on column NAMESPACE_USER_ROLE.date_updated
  is 'update time';

-- Optional Divide response-body idle interval in milliseconds.
INSERT INTO plugin_handle (ID, PLUGIN_ID, FIELD, LABEL, DATA_TYPE, TYPE, SORT, EXT_OBJ)
SELECT '1890000000000000004', '5', 'streamIdleTimeout', 'streamIdleTimeout (ms)', 1, 2, 5, '{"required":"0","rule":""}'
FROM dual WHERE NOT EXISTS (SELECT 1 FROM plugin_handle WHERE id = '1890000000000000004');

-- Explicit publication of namespace-scoped Rewrite configuration.
DECLARE
    found PLS_INTEGER;
BEGIN
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'REWRITE_REVISION_SCOPE';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE rewrite_revision_scope (
            namespace_id VARCHAR2(50 CHAR) NOT NULL,
            latest_revision NUMBER(19) NOT NULL,
            PRIMARY KEY (namespace_id)
        )';
    END IF;
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'REWRITE_REVISION';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE rewrite_revision (
            namespace_id VARCHAR2(50 CHAR) NOT NULL,
            revision NUMBER(19) NOT NULL,
            base_revision NUMBER(19) NOT NULL,
            digest VARCHAR2(64 CHAR) NOT NULL,
            payload CLOB NOT NULL,
            PRIMARY KEY (namespace_id, revision)
        )';
    END IF;
    SELECT COUNT(*) INTO found FROM user_tables WHERE table_name = 'REWRITE_REVISION_TARGET';
    IF found = 0 THEN
        EXECUTE IMMEDIATE 'CREATE TABLE rewrite_revision_target (
            namespace_id VARCHAR2(50 CHAR) NOT NULL,
            target_id VARCHAR2(128 CHAR) NOT NULL,
            revision NUMBER(19) NOT NULL,
            PRIMARY KEY (namespace_id, target_id)
        )';
    END IF;
END;
/

-- Stop all Admin instances before upgrading. Spring Integration 7 stores the expiry in UTC.
-- Only backfill missing deadlines. A retry must preserve existing leases.
DECLARE
    expiry_nullable user_tab_columns.nullable%TYPE;
BEGIN
    SELECT MAX(nullable) INTO expiry_nullable FROM user_tab_columns
    WHERE table_name = 'SHENYU_LOCK' AND column_name = 'EXPIRED_AFTER';
    IF expiry_nullable IS NULL THEN
        EXECUTE IMMEDIATE 'ALTER TABLE SHENYU_LOCK ADD (EXPIRED_AFTER TIMESTAMP)';
    END IF;
    IF expiry_nullable IS NULL OR expiry_nullable = 'Y' THEN
        EXECUTE IMMEDIATE 'UPDATE SHENYU_LOCK SET EXPIRED_AFTER = TIMESTAMP ''1970-01-01 00:00:00'' WHERE EXPIRED_AFTER IS NULL';
        EXECUTE IMMEDIATE 'ALTER TABLE SHENYU_LOCK MODIFY (EXPIRED_AFTER NOT NULL)';
    END IF;
END;
/
