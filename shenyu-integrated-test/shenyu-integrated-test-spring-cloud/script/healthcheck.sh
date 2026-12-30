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

script_dir=$(cd -- "$(dirname -- "$0")" && pwd)
eureka_url=${SHENYU_IT_EUREKA_URL:-http://localhost:8761/eureka}
health_up='^[[:space:]]*\{[[:space:]]*"status"[[:space:]]*:[[:space:]]*"UP"'

wait_for() {
    local url=$1 expected=$2 response attempt
    for ((attempt = 1; attempt <= 45; attempt++)); do
        if response=$(curl --fail --silent --max-time 2 --write-out '\n%{http_code}' "$url") &&
                [[ "${response##*$'\n'}" == 200 && "${response%$'\n'*}" =~ $expected ]]; then
            return 0
        fi
        sleep 2
    done
    echo "Timed out waiting for $url ($expected)" >&2
    return 1
}

dump_diagnostics() {
    echo "Eureka registry at ${eureka_url%/}/apps:" >&2
    curl --silent --show-error --max-time 5 "${eureka_url%/}/apps" >&2 || true
    printf '\n' >&2
    docker compose -f "$script_dir/../docker-compose.yml" logs --no-color --tail=100 >&2 || true
}

while IFS= read -r service; do
    [[ -z "$service" || "$service" == \#* ]] && continue
    wait_for "$service" "$health_up" || { dump_diagnostics; exit 1; }
done < "$script_dir/services.list"

# The gateway excludes this path from routing and responds with an empty HTTP 200.
wait_for 'http://localhost:9195/actuator/health' '^$' || { dump_diagnostics; exit 1; }

# The Java setup reads the same application's UP instance to configure the Divide route.
wait_for "${eureka_url%/}/apps/SPRINGCLOUD-TEST" '<status>UP</status>' || { dump_diagnostics; exit 1; }
