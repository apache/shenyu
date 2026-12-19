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

UPDATE namespace_plugin_rel SET enabled = 1
 WHERE namespace_id = :'ns' AND plugin_id = (SELECT id FROM plugin WHERE name = 'shadow');

INSERT INTO selector (id, plugin_id, selector_name, match_mode, selector_type, sort_code, handle,
                      enabled, logged, continued, match_restful, namespace_id)
SELECT 'bench-shadow', id, 'bench-shadow', 0, 1, 1, '', 1, 0, 1, 0, :'ns' FROM plugin WHERE name = 'shadow';

INSERT INTO selector_condition (id, selector_id, param_type, operator, param_name, param_value)
VALUES ('bench-shadow-selector', 'bench-shadow', 'uri', 'match', '/', '/bench/**');

INSERT INTO rule (id, selector_id, match_mode, rule_name, enabled, logged, match_restful, namespace_id, sort_code, handle)
VALUES ('bench-shadow-rule', 'bench-shadow', 0, 'bench-shadow-rule', 1, 0, 0, :'ns', 1, :'handle');

INSERT INTO rule_condition (id, rule_id, param_type, operator, param_name, param_value)
VALUES ('bench-shadow-condition', 'bench-shadow-rule', 'uri', 'match', '/', '/bench/**');
