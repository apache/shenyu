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

mode="${CI_CASE_MODE:-${1:-e2e}}"
changed_files_json="${CHANGED_FILES_JSON:-[]}"
full_required=false
storage_cases=()
e2e_cases=()
integration_cases=()
k8s_ingress_cases=()
run_k8s_examples=false

if ! command -v jq >/dev/null 2>&1; then
  echo "jq is required to resolve test case matrices." >&2
  exit 1
fi

add_unique() {
  local target="$1"
  local value="$2"
  local existing
  local -n values="${target}"

  for existing in "${values[@]}"; do
    if [[ "${existing}" == "${value}" ]]; then
      return
    fi
  done

  values+=("${value}")
}

add_storage_all() {
  add_unique storage_cases "e2e-h2-compose"
  add_unique storage_cases "e2e-mysql-compose"
  add_unique storage_cases "e2e-postgres-compose"
  add_unique storage_cases "e2e-opengauss-compose"
}

add_e2e_all() {
  add_storage_all
  add_unique e2e_cases "e2e-http-sync-compose"
  add_unique e2e_cases "e2e-springcloud-sync-compose"
  add_unique e2e_cases "e2e-apache-dubbo-sync-compose"
  add_unique e2e_cases "e2e-grpc-sync-compose"
  add_unique e2e_cases "e2e-websocket-sync-compose"
  add_unique e2e_cases "e2e-logging-rocketmq-compose"
  add_unique e2e_cases "e2e-logging-elasticsearch-compose"
  add_unique e2e_cases "e2e-cluster-jdbc-compose"
  add_unique e2e_cases "e2e-cluster-zookeeper-compose"
}

add_integration_all() {
  add_unique integration_cases "shenyu-integrated-test-apache-dubbo"
  add_unique integration_cases "shenyu-integrated-test-grpc"
  add_unique integration_cases "shenyu-integrated-test-http"
  add_unique integration_cases "shenyu-integrated-test-https"
  add_unique integration_cases "shenyu-integrated-test-spring-cloud"
  add_unique integration_cases "shenyu-integrated-test-websocket"
  add_unique integration_cases "shenyu-integrated-test-rewrite"
  add_unique integration_cases "shenyu-integrated-test-redirect"
  add_unique integration_cases "shenyu-integrated-test-tracing"
  add_unique integration_cases "shenyu-integrated-test-combination"
  add_unique integration_cases "shenyu-integrated-test-sdk-apache-dubbo"
  add_unique integration_cases "shenyu-integrated-test-sdk-http"
}

add_admin_register_e2e_cases() {
  add_unique e2e_cases "e2e-http-sync-compose"
  add_unique e2e_cases "e2e-springcloud-sync-compose"
  add_unique e2e_cases "e2e-apache-dubbo-sync-compose"
  add_unique e2e_cases "e2e-grpc-sync-compose"
  add_unique e2e_cases "e2e-websocket-sync-compose"
}

add_admin_register_integration_cases() {
  add_unique integration_cases "shenyu-integrated-test-apache-dubbo"
  add_unique integration_cases "shenyu-integrated-test-grpc"
  add_unique integration_cases "shenyu-integrated-test-http"
  add_unique integration_cases "shenyu-integrated-test-https"
  add_unique integration_cases "shenyu-integrated-test-spring-cloud"
  add_unique integration_cases "shenyu-integrated-test-websocket"
  add_unique integration_cases "shenyu-integrated-test-sdk-apache-dubbo"
  add_unique integration_cases "shenyu-integrated-test-sdk-http"
}

add_k8s_ingress_all() {
  add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-http"
  add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-apache-dubbo"
  add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-websocket"
  add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-grpc"
}

is_ignored_change() {
  local file="$1"

  case "${file}" in
    *.png|*.jpg|*.jpeg|*.gif|*.svg|*.ico|*.pdf|*.doc|*.docx|DISCLAIMER|*/resources/static/*)
      return 0
      ;;
    .github/*|*.md|*.txt|resources/static/*|.asf.yaml|.gitignore|.licenserc.yaml|LICENSE|NOTICE)
      return 0
      ;;
  esac

  return 1
}

is_cross_domain_test_change() {
  local file="$1"

  case "${mode}" in
    e2e)
      [[ "${file}" == shenyu-integrated-test/* ]]
      ;;
    integration)
      [[ "${file}" == shenyu-e2e/* || "${file}" == shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-*/* ]]
      ;;
    k8s-ingress)
      if [[ "${file}" == shenyu-e2e/* ]]; then
        return 0
      fi
      if [[ "${file}" == shenyu-integrated-test/* && "${file}" != shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-*/* ]]; then
        return 0
      fi
      return 1
      ;;
    k8s-examples-http)
      [[ "${file}" == shenyu-e2e/* || "${file}" == shenyu-integrated-test/* ]]
      ;;
    *)
      return 1
      ;;
  esac
}

resolve_k8s_change() {
  local file="$1"

  if [[ "${mode}" == "k8s-ingress" ]]; then
    case "${file}" in
      pom.xml|mvnw|mvnw.cmd|.mvn/*|\
      shenyu-kubernetes-controller/*|\
      shenyu-common/*|shenyu-web/*|shenyu-bootstrap/*|shenyu-admin/*|\
      shenyu-admin-listener/*|shenyu-sync-data-center/*|\
      shenyu-loadbalancer/*|shenyu-protocol/*|shenyu-register-center/*|shenyu-registry/*|\
      shenyu-plugin/pom.xml|shenyu-plugin/shenyu-plugin-api/*|shenyu-plugin/shenyu-plugin-base/*|\
      shenyu-plugin/shenyu-plugin-proxy/pom.xml|shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-rpc/pom.xml|\
      shenyu-spring-boot-starter/pom.xml|shenyu-spring-boot-starter/shenyu-spring-boot-starter-plugin/pom.xml)
        add_k8s_ingress_all
        ;;
      shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-http/*|\
      *divide*|*springmvc*|*http*)
        add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-http"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-apache-dubbo/*|\
      *apache-dubbo*|*shenyu-plugin-dubbo*|*shenyu-client-dubbo*|*shenyu-examples-dubbo*)
        add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-apache-dubbo"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-websocket/*|*websocket*)
        add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-websocket"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-k8s-ingress-grpc/*|*grpc*)
        add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-grpc"
        ;;
    esac
    return 0
  fi


  if [[ "${mode}" == "k8s-examples-http" ]]; then
    case "${file}" in
      pom.xml|mvnw|mvnw.cmd|.mvn/*|\
      shenyu-common/*|shenyu-web/*|shenyu-bootstrap/*|shenyu-admin/*|\
      shenyu-admin-listener/*|shenyu-sync-data-center/*|\
      shenyu-loadbalancer/*|shenyu-protocol/*|shenyu-register-center/*|shenyu-registry/*|\
      shenyu-plugin/pom.xml|shenyu-plugin/shenyu-plugin-api/*|shenyu-plugin/shenyu-plugin-base/*|\
      shenyu-spring-boot-starter/pom.xml|*divide*|*springmvc*|*http*)
        run_k8s_examples=true
        ;;
    esac
    return 0
  fi

  return 1
}

map_admin_register_path() {
  local file="$1"

  case "${file}" in
    shenyu-admin/src/main/java/org/apache/shenyu/admin/service/register/*|\
    shenyu-admin/src/test/java/org/apache/shenyu/admin/service/register/*)
      if [[ "${mode}" == "e2e" ]]; then
        add_admin_register_e2e_cases
      elif [[ "${mode}" == "integration" ]]; then
        add_admin_register_integration_cases
      else
        return 1
      fi
      return 0
      ;;
  esac

  return 1
}

mark_full_if_shared() {
  local file="$1"

  case "${file}" in
    pom.xml|mvnw|mvnw.cmd|.mvn/*|actions/*)
      full_required=true
      ;;
    shenyu-common/*|shenyu-web/*|shenyu-bootstrap/*|shenyu-admin/*|shenyu-admin-listener/*|shenyu-sync-data-center/*)
      full_required=true
      ;;
    shenyu-plugin/pom.xml|shenyu-plugin/shenyu-plugin-api/*|shenyu-plugin/shenyu-plugin-base/*)
      full_required=true
      ;;
    shenyu-spring-boot-starter/pom.xml|shenyu-spring-boot-starter/shenyu-spring-boot-starter-plugin/pom.xml)
      full_required=true
      ;;
  esac
}

map_direct_case_path() {
  local file="$1"

  if [[ "${mode}" == "e2e" ]]; then
    case "${file}" in
      shenyu-e2e/pom.xml|shenyu-e2e/shenyu-e2e-common/*|shenyu-e2e/shenyu-e2e-client/*|shenyu-e2e/shenyu-e2e-engine/*|shenyu-e2e/shenyu-e2e-case/pom.xml|shenyu-e2e/shenyu-e2e-case/compose/*|shenyu-e2e/shenyu-e2e-case/k8s/*)
        full_required=true
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-storage/*)
        add_storage_all
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-http/*)
        add_unique e2e_cases "e2e-http-sync-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-spring-cloud/*)
        add_unique e2e_cases "e2e-springcloud-sync-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-apache-dubbo/*)
        add_unique e2e_cases "e2e-apache-dubbo-sync-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-grpc/*)
        add_unique e2e_cases "e2e-grpc-sync-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-websocket/*)
        add_unique e2e_cases "e2e-websocket-sync-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-logging-rocketmq/*)
        add_unique e2e_cases "e2e-logging-rocketmq-compose"
        ;;
      shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-cluster/*)
        add_unique e2e_cases "e2e-cluster-jdbc-compose"
        add_unique e2e_cases "e2e-cluster-zookeeper-compose"
        ;;
    esac
  else
    case "${file}" in
      shenyu-integrated-test/pom.xml|shenyu-integrated-test/shenyu-integrated-test-common/*)
        full_required=true
        ;;
      shenyu-integrated-test/shenyu-integrated-test-apache-dubbo/*)
        add_unique integration_cases "shenyu-integrated-test-apache-dubbo"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-grpc/*)
        add_unique integration_cases "shenyu-integrated-test-grpc"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-http/*)
        add_unique integration_cases "shenyu-integrated-test-http"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-https/*)
        add_unique integration_cases "shenyu-integrated-test-https"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-spring-cloud/*)
        add_unique integration_cases "shenyu-integrated-test-spring-cloud"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-websocket/*)
        add_unique integration_cases "shenyu-integrated-test-websocket"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-rewrite/*)
        add_unique integration_cases "shenyu-integrated-test-rewrite"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-redirect/*)
        add_unique integration_cases "shenyu-integrated-test-redirect"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-tracing/*)
        add_unique integration_cases "shenyu-integrated-test-tracing"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-combination/*)
        add_unique integration_cases "shenyu-integrated-test-combination"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-sdk-apache-dubbo/*)
        add_unique integration_cases "shenyu-integrated-test-sdk-apache-dubbo"
        ;;
      shenyu-integrated-test/shenyu-integrated-test-sdk-http/*)
        add_unique integration_cases "shenyu-integrated-test-sdk-http"
        ;;
    esac
  fi


}

map_domain_path() {
  local file="$1"

  case "${file}" in
    db/*)
      if [[ "${mode}" == "e2e" ]]; then
        add_storage_all
      else
        add_unique integration_cases "shenyu-integrated-test-http"
      fi
      ;;
    *apache-dubbo*|*shenyu-plugin-dubbo*|*shenyu-client-dubbo*|*shenyu-examples-dubbo*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-apache-dubbo-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-apache-dubbo"
        add_unique integration_cases "shenyu-integrated-test-sdk-apache-dubbo"
      fi
      ;;
    *grpc*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-grpc-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-grpc"
      fi
      ;;
    *spring-cloud*|*springcloud*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-springcloud-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-spring-cloud"
      fi
      ;;
    *websocket*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-websocket-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-websocket"
      fi
      ;;
    *elasticsearch*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-logging-elasticsearch-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-http"
      fi
      ;;
    *rocketmq*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-logging-rocketmq-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-http"
      fi
      ;;
    *logging*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-logging-rocketmq-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-http"
      fi
      ;;
    *cluster*|*Cluster*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-cluster-jdbc-compose"
        add_unique e2e_cases "e2e-cluster-zookeeper-compose"
      fi
      ;;
    *rewrite*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-http-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-rewrite"
      fi
      ;;
    *redirect*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-http-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-redirect"
      fi
      ;;
    *tracing*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-http-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-tracing"
      fi
      ;;
    *https*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-http-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-https"
      fi
      ;;
    *http*|*springmvc*|*divide*)
      if [[ "${mode}" == "e2e" ]]; then
        add_unique e2e_cases "e2e-http-sync-compose"
      else
        add_unique integration_cases "shenyu-integrated-test-http"
        add_unique integration_cases "shenyu-integrated-test-sdk-http"
      fi
      ;;
    shenyu-sdk/*|shenyu-examples/shenyu-examples-sdk/*)
      if [[ "${mode}" == "integration" ]]; then
        add_unique integration_cases "shenyu-integrated-test-sdk-http"
        add_unique integration_cases "shenyu-integrated-test-sdk-apache-dubbo"
      fi
      ;;
    # A plugin that does not name a protocol still runs inside the http integration suite, which
    # drives the whole plugin chain against a real gateway. A change there can break that suite
    # without touching any http|divide|springmvc path, so fall back to the http case instead of
    # selecting nothing.
    shenyu-plugin/*)
      if [[ "${mode}" == "integration" ]]; then
        add_unique integration_cases "shenyu-integrated-test-http"
      fi
      ;;
  esac
}

while IFS= read -r file; do
  [[ -n "${file}" ]] || continue

  if [[ "${mode}" == "e2e" ]]; then
    case "${file}" in
      .github/scripts/select-e2e-sync.sh)
        add_admin_register_e2e_cases
        add_unique e2e_cases "e2e-logging-rocketmq-compose"
        continue
        ;;
      .github/workflows/e2e-k8s.yml|.github/scripts/*e2e-maven-repository*|.github/scripts/resolve-test-case-matrix.sh|.github/scripts/resolve-test-case-matrix-test.sh)
        full_required=true
        continue
        ;;
    esac
  fi

  if [[ "${mode}" == "k8s-ingress" ]]; then
    case "${file}" in
      shenyu-e2e/shenyu-e2e-case/compose/fixtures/grpc/*)
        add_unique k8s_ingress_cases "shenyu-integrated-test-k8s-ingress-grpc"
        continue
        ;;
      .github/workflows/integrated-test-k8s-ingress.yml|.github/scripts/resolve-example-projects.py|actions/*)
        add_k8s_ingress_all
        continue
        ;;
    esac
  fi

  # Changes to the workflow or shared preparation code must exercise the matrix.
  if [[ "${mode}" == "integration" ]]; then
    case "${file}" in
      shenyu-e2e/shenyu-e2e-case/compose/fixtures/grpc/*)
        add_unique integration_cases "shenyu-integrated-test-grpc"
        continue
        ;;
      shenyu-e2e/shenyu-e2e-case/compose/fixtures/websocket/*)
        add_unique integration_cases "shenyu-integrated-test-websocket"
        continue
        ;;
      .github/workflows/integrated-test.yml|.github/scripts/resolve-example-projects.py|.github/scripts/resolve-test-case-matrix*|actions/*)
        full_required=true
        continue
        ;;
    esac
  fi

  if [[ "${mode}" == "k8s-examples-http" ]]; then
    case "${file}" in
      .github/workflows/k8s-examples-http.yml|.github/scripts/install-k3s*|.github/scripts/free-disk-space*|actions/*|\
      shenyu-e2e/shenyu-e2e-case/k8s/http-smoke/*|shenyu-e2e/shenyu-e2e-case/compose/fixtures/httpbin.py|\
      shenyu-e2e/pom.xml|shenyu-e2e/shenyu-e2e-client/*|shenyu-e2e/shenyu-e2e-common/*|shenyu-e2e/shenyu-e2e-engine/*|\
      shenyu-e2e/shenyu-e2e-case/pom.xml|shenyu-e2e/shenyu-e2e-case/shenyu-e2e-case-http/*)
        run_k8s_examples=true
        continue
        ;;
    esac
  fi

  if is_ignored_change "${file}"; then
    continue
  fi

  if is_cross_domain_test_change "${file}"; then
    continue
  fi

  if resolve_k8s_change "${file}"; then
    continue
  fi

  if map_admin_register_path "${file}"; then
    continue
  fi

  if [[ "$(basename "${file}")" == "pom.xml" && -f "${file}" ]] && grep -q "<modules>" "${file}"; then
    full_required=true
  fi

  mark_full_if_shared "${file}"
  map_direct_case_path "${file}"
  map_domain_path "${file}"
done < <(printf '%s' "${changed_files_json}" | jq -r '.[]')

if [[ "${full_required}" == "true" ]]; then
  if [[ "${mode}" == "e2e" ]]; then
    add_e2e_all
  else
    add_integration_all
  fi
fi

storage_matrix="$(printf '%s\n' "${storage_cases[@]}" | jq -R . | jq -cs '{include: map(select(length > 0) | {case:"shenyu-e2e-case-storage", script:.})}')"
e2e_matrix="$(printf '%s\n' "${e2e_cases[@]}" | jq -R . | jq -cs '
  def case_config:
    {
      "e2e-http-sync-compose": {
        case: "shenyu-e2e-case-http",
        example_projects: ""
      },
      "e2e-springcloud-sync-compose": {
        case: "shenyu-e2e-case-spring-cloud",
        example_projects: ":shenyu-examples-eureka,:shenyu-examples-springcloud-fixture"
      },
      "e2e-apache-dubbo-sync-compose": {
        case: "shenyu-e2e-case-apache-dubbo",
        example_projects: ":shenyu-examples-apache-dubbo-fixture"
      },
      "e2e-grpc-sync-compose": {
        case: "shenyu-e2e-case-grpc",
        example_projects: ""
      },
      "e2e-websocket-sync-compose": {
        case: "shenyu-e2e-case-websocket",
        example_projects: ""
      },
      "e2e-logging-elasticsearch-compose": {
        case: "shenyu-e2e-case-logging-elasticsearch",
        example_projects: ""
      },
      "e2e-logging-rocketmq-compose": {
        case: "shenyu-e2e-case-logging-rocketmq",
        example_projects: ""
      },
      "e2e-cluster-jdbc-compose": {
        case: "shenyu-e2e-case-cluster",
        example_projects: ""
      },
      "e2e-cluster-zookeeper-compose": {
        case: "shenyu-e2e-case-cluster",
        example_projects: ""
      }
    }[.];

  {include: map(select(length > 0) | ({script: .} + case_config))}
')"
integration_matrix="$(printf '%s\n' "${integration_cases[@]}" | jq -R . | jq -cs '{include: map(select(length > 0) | {case:.})}')"
k8s_ingress_matrix="$(printf '%s\n' "${k8s_ingress_cases[@]}" | jq -R . | jq -cs '{include: map(select(length > 0) | {case:.})}')"

run_storage=$([[ "${#storage_cases[@]}" -gt 0 ]] && echo true || echo false)
run_e2e_cases=$([[ "${#e2e_cases[@]}" -gt 0 ]] && echo true || echo false)
run_e2e=$([[ "${run_storage}" == "true" || "${run_e2e_cases}" == "true" ]] && echo true || echo false)
run_integration=$([[ "${#integration_cases[@]}" -gt 0 ]] && echo true || echo false)
run_k8s_ingress=$([[ "${#k8s_ingress_cases[@]}" -gt 0 ]] && echo true || echo false)

{
  echo "run_storage=${run_storage}"
  echo "run_e2e_cases=${run_e2e_cases}"
  echo "run_e2e=${run_e2e}"
  echo "storage_matrix=${storage_matrix}"
  echo "e2e_matrix=${e2e_matrix}"
  echo "run_integration=${run_integration}"
  echo "integration_matrix=${integration_matrix}"
  echo "k8s_ingress_matrix=${k8s_ingress_matrix}"
  echo "full_required=${full_required}"
  echo "run_k8s_ingress=${run_k8s_ingress}"
  echo "run_k8s_examples=${run_k8s_examples}"
} >> "${GITHUB_OUTPUT}"

echo "Full required: ${full_required}"
echo "Storage matrix: ${storage_matrix}"
echo "E2E matrix: ${e2e_matrix}"
echo "Integration matrix: ${integration_matrix}"
echo "K8s ingress matrix: ${k8s_ingress_matrix}"
echo "Run k8s ingress: ${run_k8s_ingress}"
echo "Run k8s examples: ${run_k8s_examples}"
