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

wait_for() {
    local url=$1 expected=$2 response attempt
    for ((attempt = 1; attempt <= 45; attempt++)); do
        if response=$(curl --fail --silent --max-time 2 "$url") && [[ "$response" == *"$expected"* ]]; then
            return 0
        fi
        sleep 2
    done
    echo "Timed out waiting for $url ($expected)" >&2
    return 1
}

while IFS= read -r service; do
    [[ -z "$service" || "$service" == \#* ]] && continue
    wait_for "$service" "" || exit 1
done < "$(dirname "$0")/services.list"

wait_for "http://localhost:8761/eureka/apps/SPRINGCLOUD-TEST" '<status>UP</status>'
