#!/usr/bin/env bash
#
# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements.  See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License.  You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
readonly SCRIPT_DIR
readonly RESOLVER="${SCRIPT_DIR}/resolve-test-case-matrix.sh"

read_output() {
  local output_file="$1"
  local output_name="$2"

  awk -F= -v name="${output_name}" '$1 == name { sub(/^[^=]*=/, ""); print }' "${output_file}"
}

assert_output() {
  local mode="$1"
  local changed_files_json="$2"
  local output_name="$3"
  local expected="$4"
  local output_file
  local actual

  output_file="$(mktemp)"
  CI_CASE_MODE="${mode}" \
    CHANGED_FILES_JSON="${changed_files_json}" \
    GITHUB_OUTPUT="${output_file}" \
    bash "${RESOLVER}" >/dev/null

  actual="$(read_output "${output_file}" "${output_name}")"
  rm -f "${output_file}"

  if [[ "${actual}" != "${expected}" ]]; then
    echo "Expected ${output_name}=${expected} for ${mode}:${changed_files_json}, got ${actual}" >&2
    return 1
  fi
}

assert_file_output() {
  local mode="$1"
  local changed_file="$2"
  local output_name="$3"
  local expected="$4"
  local changed_files_json

  changed_files_json="$(jq -cn --arg file "${changed_file}" '[ $file ]')"
  assert_output "${mode}" "${changed_files_json}" "${output_name}" "${expected}"
}

assert_ci_output() {
  local changed_files_json="$1"
  local expected="$2"
  local output_file
  local actual

  output_file="$(mktemp)"
  CHANGED_FILES_JSON="${changed_files_json}" \
    GITHUB_OUTPUT="${output_file}" \
    bash "${SCRIPT_DIR}/resolve-ci-modules.sh" >/dev/null
  actual="$(read_output "${output_file}" "has_code_changes")"
  rm -f "${output_file}"

  if [[ "${actual}" != "${expected}" ]]; then
    echo "Expected has_code_changes=${expected} for ${changed_files_json}, got ${actual}" >&2
    return 1
  fi
}

assert_ci_ignored() {
  assert_ci_output "$(jq -cn --arg file "$1" '[ $file ]')" "false"
}

assert_file_output "k8s-ingress" \
  "shenyu-client/shenyu-client-mcp/shenyu-client-mcp-common/pom.xml" \
  "run_k8s_ingress" "false"
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-common/pom.xml" \
  "run_k8s_ingress" "false"
assert_file_output "k8s-ingress" \
  "shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-grpc/pom.xml" \
  "run_k8s_ingress" "true"
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-grpc/pom.xml" \
  "run_k8s_ingress" "true"
assert_file_output "k8s-ingress" "shenyu-common/pom.xml" "run_k8s_ingress" "true"
assert_file_output "k8s-ingress" "pom.xml" "run_k8s_ingress" "true"

assert_file_output "k8s-examples-http" \
  "shenyu-client/shenyu-client-mcp/shenyu-client-mcp-common/pom.xml" \
  "run_k8s_examples" "false"
assert_file_output "k8s-examples-http" \
  "shenyu-examples/shenyu-examples-grpc/pom.xml" \
  "run_k8s_examples" "false"
assert_file_output "k8s-examples-http" \
  "shenyu-examples/shenyu-examples-http/pom.xml" \
  "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide/pom.xml" \
  "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "shenyu-bootstrap/pom.xml" "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "shenyu-e2e/shenyu-e2e-case/k8s/http-smoke/shenyu-service.yml" "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "shenyu-e2e/shenyu-e2e-case/compose/fixtures/httpbin.py" "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "shenyu-e2e/shenyu-e2e-client/pom.xml" "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "pom.xml" "run_k8s_examples" "true"

readonly E2E_GRPC="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-grpc/compose/script/e2e-grpc-sync-compose.sh"
readonly E2E_CLUSTER="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-cluster/compose/script/e2e-cluster-jdbc-compose.sh"
readonly E2E_RABBITMQ="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-logging-rabbitmq/compose/script/e2e-logging-rabbitmq-compose.sh"
readonly E2E_RABBITMQ_CASE="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-logging-rabbitmq/src/test/java/org/apache/shenyu/e2e/testcase/logging/rabbitmq/DividePluginCases.java"
readonly E2E_ELASTICSEARCH="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-logging-elasticsearch/compose/script/e2e-logging-elasticsearch-compose.sh"
readonly E2E_ELASTICSEARCH_CASE="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-logging-elasticsearch/src/test/java/org/apache/shenyu/e2e/testcase/logging/elasticsearch/DividePluginCases.java"
readonly IT_GRPC="shenyu-integrated-test/shenyu-integrated-test-grpc/src/test/java/GrpcPluginTest.java"
readonly IT_K8S_GRPC="shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-grpc/script/healthcheck.sh"
readonly PROD_GRPC="shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-grpc/pom.xml"
readonly ADMIN_REGISTER="shenyu-admin/src/main/java/org/apache/shenyu/admin/service/register/AbstractShenyuClientRegisterServiceImpl.java"
readonly ADMIN_SERVICE="shenyu-admin/src/main/java/org/apache/shenyu/admin/service/impl/PluginServiceImpl.java"
readonly CLUSTER_SERVICE="shenyu-admin/src/main/java/org/apache/shenyu/admin/mode/cluster/filter/ClusterForwardFilter.java"
readonly ALL_K8S_INGRESS_MATRIX='{"include":[{"case":"shenyu-integrated-test-k8s-ingress-http"},{"case":"shenyu-integrated-test-k8s-ingress-apache-dubbo"},{"case":"shenyu-integrated-test-k8s-ingress-websocket"},{"case":"shenyu-integrated-test-k8s-ingress-grpc"}]}'
readonly CLUSTER_E2E_MATRIX='{"include":[{"script":"e2e-cluster-jdbc-compose","case":"shenyu-e2e-case-cluster","example_projects":""},{"script":"e2e-cluster-zookeeper-compose","case":"shenyu-e2e-case-cluster","example_projects":""}]}'
readonly ADMIN_REGISTER_E2E_MATRIX='{"include":[{"script":"e2e-http-sync-compose","case":"shenyu-e2e-case-http","example_projects":""},{"script":"e2e-springcloud-sync-compose","case":"shenyu-e2e-case-spring-cloud","example_projects":":shenyu-examples-eureka,:shenyu-examples-springcloud-fixture"},{"script":"e2e-apache-dubbo-sync-compose","case":"shenyu-e2e-case-apache-dubbo","example_projects":":shenyu-examples-apache-dubbo-fixture"},{"script":"e2e-grpc-sync-compose","case":"shenyu-e2e-case-grpc","example_projects":""},{"script":"e2e-websocket-sync-compose","case":"shenyu-e2e-case-websocket","example_projects":""}]}'
ALL_E2E_MATRIX="$(jq -c '.include += [{script:"e2e-logging-rocketmq-compose",case:"shenyu-e2e-case-logging-rocketmq",example_projects:""},{script:"e2e-logging-elasticsearch-compose",case:"shenyu-e2e-case-logging-elasticsearch",example_projects:""},{script:"e2e-cluster-jdbc-compose",case:"shenyu-e2e-case-cluster",example_projects:""},{script:"e2e-cluster-zookeeper-compose",case:"shenyu-e2e-case-cluster",example_projects:""}]' <<< "${ADMIN_REGISTER_E2E_MATRIX}")"
readonly ALL_E2E_MATRIX
for e2e_ci_file in .github/workflows/e2e-k8s.yml \
  .github/scripts/resolve-test-case-matrix.sh .github/scripts/resolve-test-case-matrix-test.sh; do
  assert_file_output "e2e" "${e2e_ci_file}" "run_storage" "true"
  assert_file_output "e2e" "${e2e_ci_file}" "e2e_matrix" "${ALL_E2E_MATRIX}"
done
assert_file_output "e2e" ".github/workflows/pr-comment-commands.yml" "run_e2e" "false"
assert_file_output "e2e" ".github/workflows/issue-label.yml" "run_e2e" "false"
CLUSTER_SERVICE_E2E_MATRIX="$(jq -cn --argjson cluster "${CLUSTER_E2E_MATRIX}" --argjson all "${ALL_E2E_MATRIX}" \
  '{include: ($cluster.include + ($all.include | map(select(.case != "shenyu-e2e-case-cluster"))))}')"
readonly CLUSTER_SERVICE_E2E_MATRIX
readonly ADMIN_REGISTER_IT_MATRIX='{"include":[{"case":"shenyu-integrated-test-apache-dubbo"},{"case":"shenyu-integrated-test-grpc"},{"case":"shenyu-integrated-test-http"},{"case":"shenyu-integrated-test-https"},{"case":"shenyu-integrated-test-spring-cloud"},{"case":"shenyu-integrated-test-websocket"},{"case":"shenyu-integrated-test-sdk-apache-dubbo"},{"case":"shenyu-integrated-test-sdk-http"}]}'

readonly E2E_CLUSTER_DIR="shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-cluster"

# Every cluster case change runs both backends, including files with HTTP in the name.
for cluster_file in \
  "${E2E_CLUSTER_DIR}/pom.xml" \
  "${E2E_CLUSTER_DIR}/compose/script/e2e-cluster-jdbc-compose.sh" \
  "${E2E_CLUSTER_DIR}/compose/script/e2e-cluster-zookeeper-compose.sh" \
  "${E2E_CLUSTER_DIR}/compose/shenyu-examples-http-compose.yml" \
  "${E2E_CLUSTER_DIR}/src/test/java/org/apache/shenyue/e2e/testcase/cluster/DividePluginTest.java"; do
  assert_file_output "e2e" "${cluster_file}" "e2e_matrix" "${CLUSTER_E2E_MATRIX}"
  assert_file_output "e2e" "${cluster_file}" "full_required" "false"
  assert_file_output "e2e" "${cluster_file}" "run_storage" "false"
  assert_file_output "e2e" "${cluster_file}" "run_e2e_cases" "true"
  assert_file_output "integration" "${cluster_file}" "run_integration" "false"
  assert_file_output "k8s-ingress" "${cluster_file}" "run_k8s_ingress" "false"
done
assert_output "e2e" "$(jq -cn --arg dir "${E2E_CLUSTER_DIR}" \
  '[$dir + "/compose/script/e2e-cluster-jdbc-compose.sh", $dir + "/compose/script/e2e-cluster-zookeeper-compose.sh"]')" \
  "e2e_matrix" "${CLUSTER_E2E_MATRIX}"

# Admin cluster changes keep the shared-code policy and include both cluster backends.
for cluster_file in \
  "shenyu-admin/src/main/java/org/apache/shenyu/admin/mode/cluster/impl/jdbc/ClusterSelectMasterServiceJdbcImpl.java" \
  "shenyu-admin/src/main/java/org/apache/shenyu/admin/mode/cluster/impl/zookeeper/ClusterSelectMasterServiceZookeeperImpl.java" \
  "shenyu-admin/src/main/resources/mappers/cluster-master-sqlmap.xml"; do
  assert_file_output "e2e" "${cluster_file}" "full_required" "true"
  assert_file_output "e2e" "${cluster_file}" "e2e_matrix" \
    "${CLUSTER_SERVICE_E2E_MATRIX}"
done
assert_file_output "e2e" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-dubbo/shenyu-plugin-apache-dubbo/src/main/resources/META-INF/dubbo/org.apache.dubbo.rpc.cluster.LoadBalance" \
  "e2e_matrix" \
  '{"include":[{"script":"e2e-apache-dubbo-sync-compose","case":"shenyu-e2e-case-apache-dubbo","example_projects":":shenyu-examples-apache-dubbo-fixture"}]}'

# Non-code PRs still run required workflows, but must not schedule builds or E2E.
for ignored_file in .asf.yaml README.md DISCLAIMER \
  shenyu-admin/src/main/resources/static/app.js \
  shenyu-common/docs/guide.txt; do
  assert_ci_ignored "${ignored_file}"
  assert_file_output "e2e" "${ignored_file}" "run_e2e" "false"
done
for extension in png jpg jpeg gif svg ico pdf doc docx; do
  assert_ci_ignored "shenyu-common/docs/example.${extension}"
  assert_file_output "e2e" "shenyu-common/docs/example.${extension}" "run_e2e" "false"
done
assert_output "e2e" '[".asf.yaml", "shenyu-common/docs/example.png", "pom.xml"]' "run_e2e" "true"
assert_ci_output '["pom.xml"]' "true"
assert_ci_output '[".asf.yaml", "shenyu-common/docs/example.png", "pom.xml"]' "true"
assert_ci_output "$(jq -cn --arg file "${ADMIN_SERVICE}" '[ $file ]')" "true"
assert_ci_output "$(jq -cn --arg file "${ADMIN_SERVICE}" '["README.md", $file]')" "true"
assert_output "e2e" "$(jq -cn --arg file "${ADMIN_SERVICE}" '["README.md", $file]')" "run_e2e" "true"

assert_ci_ignored "${E2E_GRPC}"
assert_file_output "e2e" "${E2E_GRPC}" "e2e_matrix" \
  '{"include":[{"script":"e2e-grpc-sync-compose","case":"shenyu-e2e-case-grpc","example_projects":""}]}'
assert_ci_ignored "${E2E_CLUSTER}"
assert_file_output "e2e" "${E2E_CLUSTER}" "e2e_matrix" "${CLUSTER_E2E_MATRIX}"
assert_file_output "e2e" "${CLUSTER_SERVICE}" "e2e_matrix" "${CLUSTER_SERVICE_E2E_MATRIX}"
assert_file_output "e2e" "${E2E_RABBITMQ}" "e2e_matrix" \
  '{"include":[{"script":"e2e-logging-rocketmq-compose","case":"shenyu-e2e-case-logging-rocketmq","example_projects":""}]}'
assert_file_output "e2e" "${E2E_RABBITMQ_CASE}" "e2e_matrix" \
  '{"include":[{"script":"e2e-logging-rocketmq-compose","case":"shenyu-e2e-case-logging-rocketmq","example_projects":""}]}'
assert_file_output "e2e" "${E2E_ELASTICSEARCH}" "e2e_matrix" \
  '{"include":[{"script":"e2e-logging-elasticsearch-compose","case":"shenyu-e2e-case-logging-elasticsearch","example_projects":""}]}'
assert_file_output "e2e" "${E2E_ELASTICSEARCH_CASE}" "e2e_matrix" \
  '{"include":[{"script":"e2e-logging-elasticsearch-compose","case":"shenyu-e2e-case-logging-elasticsearch","example_projects":""}]}'
assert_file_output "e2e" "pom.xml" "e2e_matrix" "${ALL_E2E_MATRIX}"
assert_file_output "e2e" "shenyu-e2e/shenyu-e2e-case/pom.xml" "e2e_matrix" "${ALL_E2E_MATRIX}"
assert_file_output "e2e" "shenyu-common/pom.xml" "e2e_matrix" "${ALL_E2E_MATRIX}"
assert_file_output "integration" "shenyu-e2e/shenyu-e2e-case/compose/fixtures/grpc/grpc_fixture.py" "integration_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-grpc"}]}'
assert_file_output "integration" "shenyu-e2e/shenyu-e2e-case/compose/fixtures/websocket/websocket_fixture.py" "integration_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-websocket"}]}'
assert_file_output "integration" "${E2E_GRPC}" "run_integration" "false"
assert_file_output "k8s-ingress" "shenyu-e2e/shenyu-e2e-case/compose/fixtures/grpc/grpc_fixture.py" "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-grpc"}]}'
assert_file_output "k8s-ingress" "${E2E_GRPC}" "run_k8s_ingress" "false"

assert_ci_ignored "${IT_GRPC}"
assert_file_output "integration" "${IT_GRPC}" "integration_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-grpc"}]}'
assert_file_output "e2e" "${IT_GRPC}" "run_e2e" "false"
assert_file_output "k8s-ingress" "${IT_GRPC}" "run_k8s_ingress" "false"

readonly IT_REDIRECT="shenyu-integrated-test/shenyu-integrated-test-redirect/src/test/java/org/apache/shenyu/integrated/test/redirect/RedirectPluginTest.java"
assert_file_output "integration" "${IT_REDIRECT}" "integration_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-redirect"}]}'
assert_file_output "e2e" "${IT_REDIRECT}" "run_e2e" "false"
assert_file_output "k8s-ingress" "${IT_REDIRECT}" "run_k8s_ingress" "false"
assert_file_output "integration" \
  "shenyu-plugin/shenyu-plugin-redirect/src/main/java/org/apache/shenyu/plugin/redirect/PostRedirectWafPlugin.java" \
  "integration_matrix" '{"include":[{"case":"shenyu-integrated-test-redirect"}]}'

assert_ci_ignored "${IT_K8S_GRPC}"
assert_file_output "k8s-ingress" "${IT_K8S_GRPC}" "run_k8s_ingress" "true"
assert_file_output "integration" "${IT_K8S_GRPC}" "run_integration" "false"
assert_file_output "e2e" "${IT_K8S_GRPC}" "run_e2e" "false"

assert_file_output "integration" "${PROD_GRPC}" "run_integration" "true"
assert_file_output "e2e" "${PROD_GRPC}" "run_e2e" "true"
assert_file_output "k8s-ingress" "${PROD_GRPC}" "run_k8s_ingress" "true"

assert_file_output "k8s-ingress" "${PROD_GRPC}" "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-grpc"}]}'
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-websocket/pom.xml" \
  "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-websocket"}]}'
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide/pom.xml" \
  "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-http"}]}'
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-dubbo/shenyu-plugin-apache-dubbo/pom.xml" \
  "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-apache-dubbo"}]}'
assert_output "k8s-ingress" \
  '["shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-grpc/pom.xml","shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-websocket/pom.xml","shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/shenyu-plugin-grpc/src/main/java/GrpcPlugin.java"]' \
  "k8s_ingress_matrix" \
  '{"include":[{"case":"shenyu-integrated-test-k8s-ingress-grpc"},{"case":"shenyu-integrated-test-k8s-ingress-websocket"}]}'
assert_file_output "k8s-ingress" "shenyu-common/pom.xml" "k8s_ingress_matrix" \
  "${ALL_K8S_INGRESS_MATRIX}"
assert_file_output "k8s-ingress" \
  "shenyu-plugin/shenyu-plugin-ai/shenyu-plugin-ai-common/pom.xml" \
  "k8s_ingress_matrix" '{"include":[]}'
assert_file_output "k8s-ingress" ".github/workflows/integrated-test-k8s-ingress.yml" \
  "k8s_ingress_matrix" "${ALL_K8S_INGRESS_MATRIX}"
assert_file_output "k8s-ingress" ".github/scripts/resolve-test-case-matrix.sh" \
  "run_k8s_ingress" "false"
assert_file_output "k8s-ingress" ".github/scripts/resolve-test-case-matrix.sh" \
  "k8s_ingress_matrix" '{"include":[]}'
assert_file_output "k8s-ingress" ".github/scripts/resolve-test-case-matrix-test.sh" \
  "run_k8s_ingress" "false"
assert_file_output "k8s-ingress" ".github/scripts/resolve-test-case-matrix-test.sh" \
  "k8s_ingress_matrix" '{"include":[]}'

assert_file_output "e2e" "${ADMIN_REGISTER}" "full_required" "false"
assert_file_output "e2e" "${ADMIN_REGISTER}" "run_storage" "false"
assert_file_output "e2e" "${ADMIN_REGISTER}" "e2e_matrix" "${ADMIN_REGISTER_E2E_MATRIX}"
assert_file_output "integration" "${ADMIN_REGISTER}" "full_required" "false"
assert_file_output "integration" "${ADMIN_REGISTER}" "integration_matrix" "${ADMIN_REGISTER_IT_MATRIX}"
assert_file_output "k8s-ingress" "${ADMIN_REGISTER}" "k8s_ingress_matrix" "${ALL_K8S_INGRESS_MATRIX}"
assert_file_output "k8s-examples-http" "${ADMIN_REGISTER}" "run_k8s_examples" "true"
assert_file_output "e2e" "${ADMIN_SERVICE}" "full_required" "true"
assert_file_output "integration" "${ADMIN_SERVICE}" "full_required" "true"

for infrastructure in \
  .github/scripts/prepare-e2e-maven-repository.sh \
  .github/scripts/e2e-maven-repository.py \
  .github/scripts/prepare-e2e-maven-repository-test.sh; do
  assert_file_output "e2e" "${infrastructure}" "full_required" "true"
  assert_file_output "e2e" "${infrastructure}" "run_storage" "true"
  assert_file_output "e2e" "${infrastructure}" "run_e2e_cases" "true"
done


assert_file_output "k8s-examples-http" ".github/workflows/k8s-examples-http.yml" "run_k8s_examples" "true"
assert_file_output "k8s-examples-http" "actions/setup-java-with-retry/action.yml" "run_k8s_examples" "true"
assert_file_output "e2e" ".github/scripts/select-e2e-sync.sh" "run_e2e_cases" "true"
echo "CI test routing tests passed"
