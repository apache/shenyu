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

# Temporary until apolloconfig/apollo-java#152 ships in a release.
version="$(sed -n 's|.*<apollo.version>\([^<]*\)</apollo.version>.*|\1|p' pom.xml)"
[[ "$version" =~ ^2\.6\.0-shenyu-([a-f0-9]{40})$ ]]
revision="${BASH_REMATCH[1]}"
src="$(mktemp -d)"
trap 'rm -rf -- "$src"' EXIT
git init -q "$src"
git -C "$src" fetch -q --depth=1 https://github.com/apolloconfig/apollo-java.git "$revision"
git -C "$src" checkout -q --detach "$revision"
./mvnw -B -ntp "$@" -Drevision="$version" -f "$src/pom.xml" -pl apollo-client,apollo-openapi -am \
    -DskipTests -Dmaven.javadoc.skip=true install
