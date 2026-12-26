#!/bin/bash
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
#

# shellcheck source=.github/scripts/select-e2e-sync.sh
source "$(dirname "$0")/../../../../../.github/scripts/select-e2e-sync.sh"

# init kubernetes for mysql
SHENYU_TESTCASE_DIR=$(dirname "$(dirname "$(dirname "$(dirname "$0")")")")
bash "${SHENYU_TESTCASE_DIR}"/k8s/script/storage/storage_init_mysql.sh || exit $?

# Merge the verified external provider into the existing MySQL driver mount.
python3 .github/scripts/external-eureka-runtime.py install \
  "${SHENYU_EUREKA_RUNTIME:?Prepare the external Eureka runtime first}" /tmp/shenyu-e2e/mysql/driver || exit 1

# init register center
CUR_PATH=$(readlink -f "$(dirname "$0")")
PRGDIR=$(dirname "$CUR_PATH")
# init shenyu sync

docker network create -d bridge shenyu

for sync in "${SYNC_ARRAY[@]}"; do
  echo -e "------------------\n"
  echo "[Start ${sync} synchronous] create shenyu-admin-${sync}.yml shenyu-bootstrap-${sync}.yml "
  SYNC_COMPOSE_FILE="$SHENYU_TESTCASE_DIR"/compose/sync/shenyu-sync-"${sync}"-eureka.yml
  docker compose -f "$SYNC_COMPOSE_FILE" up -d --quiet-pull shenyu-mysql shenyu-admin || exit 1
  sh "$SHENYU_TESTCASE_DIR"/k8s/script/healthcheck.sh http://localhost:31095/actuator/health || exit 1
  docker compose -f "$SYNC_COMPOSE_FILE" up -d --quiet-pull shenyu-bootstrap || exit 1
  sh "$SHENYU_TESTCASE_DIR"/k8s/script/healthcheck.sh http://localhost:31195/actuator/health || exit 1
  docker compose -f "${PRGDIR}"/shenyu-examples-springcloud-compose.yml up -d --quiet-pull || exit 1
  sh "$SHENYU_TESTCASE_DIR"/k8s/script/healthcheck.sh http://localhost:30884/springcloud/actuator/health || exit 1
  docker ps -a

  registered=false
  for _ in $(seq 1 30); do
    app_count=$(curl -s http://localhost:30761/eureka/apps | grep -c "<application>" || true)
    echo "http://localhost:30761/eureka/apps app count ${app_count}"
    if [[ "${app_count}" -gt 0 ]]; then
      registered=true
      break
    fi
    sleep 2
  done

  if [[ "${registered}" != "true" ]]; then
    echo "Timed out waiting for applications to register with Eureka"
    exit 1
  fi

  sleep 10s
  ## run e2e-test
  bash .github/scripts/maven-with-retry.sh ./mvnw -B -f ./shenyu-e2e/pom.xml -pl shenyu-e2e-case/shenyu-e2e-case-spring-cloud -am test
  # shellcheck disable=SC2181
  if (($?)); then
    echo "${sync}-sync-e2e-test failed"
    echo "------------------"
    echo "shenyu-admin log:"
    echo "------------------"
    docker compose -f "$SYNC_COMPOSE_FILE" logs shenyu-admin
    echo "shenyu-bootstrap log:"
    echo "------------------"
    docker compose -f "$SYNC_COMPOSE_FILE" logs shenyu-bootstrap
    echo "shenyu-examples-springcloud log:"
    echo "------------------"
    docker compose -f "${PRGDIR}"/shenyu-examples-springcloud-compose.yml logs shenyu-examples-springcloud-fixture
    exit 1
  fi
  docker compose -f "$SYNC_COMPOSE_FILE" down
  docker compose -f "${PRGDIR}"/shenyu-examples-springcloud-compose.yml down
  echo "[Remove ${sync} synchronous] delete shenyu-admin-${sync}.yml shenyu-bootstrap-${sync}.yml "
done
