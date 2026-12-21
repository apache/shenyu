#!/usr/bin/env bash

# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements.  See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership.  The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License.  You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# Mutation check for the selector index.
#
# Each mutation breaks one production invariant on purpose. A mutation that leaves
# the tests green proves that no test covers that invariant.
#
# The reactor dependencies must be installed first:
#   ./mvnw -pl shenyu-plugin/shenyu-plugin-base -am install -DskipTests
#
# Usage: bash script/mutation-check-selector-index.sh [worktree]
set -u
WT="${1:-$(cd "$(dirname "$0")/.." && pwd)}"
IDX="$WT/shenyu-plugin/shenyu-plugin-base/src/main/java/org/apache/shenyu/plugin/base/cache/SelectorIndex.java"
CACHE="$WT/shenyu-plugin/shenyu-plugin-base/src/main/java/org/apache/shenyu/plugin/base/cache/BaseDataCache.java"
BACKUP=$(mktemp -d)
cp "$IDX" "$BACKUP/SelectorIndex.java"
cp "$CACHE" "$BACKUP/BaseDataCache.java"

restore() {
  cp "$BACKUP/SelectorIndex.java" "$IDX"
  cp "$BACKUP/BaseDataCache.java" "$CACHE"
}

# Runs the index test classes in the module only. The reactor dependencies are
# installed, so -am is not used: -am would also run the other modules' test phase,
# where the -Dtest selector matches nothing and surefire fails the build before this
# module is ever reached.
run_tests() {
  local log="$1"
  cd "$WT" || exit 1
  ./mvnw -pl shenyu-plugin/shenyu-plugin-base test \
    -Dtest='SelectorIndexTest,SelectorIndexEquivalenceTest,SelectorIndexWiringTest,SelectorCacheConcurrentWriteTest' \
    -DfailIfNoTests=false -Dsurefire.failIfNoSpecifiedTests=false \
    -Dcheckstyle.skip=true -Drat.skip=true -Djacoco.skip=true \
    -Dfile.encoding=UTF-8 > "$log" 2>&1
}

# The module must actually have run its tests, otherwise a build that failed early
# would be read as "all tests green".
assert_module_ran() {
  local log="$1"
  if ! grep -q "in org.apache.shenyu.plugin.base.cache.SelectorIndexTest" "$log"; then
    echo "RUN FAILED (the module did not reach its tests)"
    grep -E "ERROR|BUILD" "$log" | tail -5
    return 1
  fi
  return 0
}

report() {
  local name="$1" log="$2"
  local failed
  failed=$(grep -cE "<<< (FAILURE|ERROR)!" "$log")
  local summary
  summary=$(grep -E "Tests run:.*in org" "$log" \
    | sed 's/.*Tests run: \([0-9]*\), Failures: \([0-9]*\), Errors: \([0-9]*\).*/\1\/\2\/\3/' | tr '\n' ' ')
  if [ "${failed:-0}" -gt 0 ]; then
    echo "CAUGHT   $name   [run/fail/err per class: $summary]"
    grep -E "<<< (FAILURE|ERROR)!" "$log" | sed 's/^/           /' | head -6
  else
    echo "MISSED   $name   [run/fail/err per class: $summary]"
  fi
}

# The anchors are single-line snippets. Each mutation replaces one of them with a
# snippet that breaks the invariant it stands for. The target file defaults to the
# index; a mutation that touches another file names it.
mutate() {
  local name="$1" from="$2" to="$3" target="${4:-$IDX}" count="${5:-1}"
  restore
  # The python on PATH on this machine is the Microsoft Store stub, which exits with
  # 49 and does nothing, so the real launcher is used.
  FROM="$from" TO="$to" COUNT="$count" py - "$target" <<'PYEOF'
import os
import sys
path = sys.argv[1]
frm = os.environ['FROM']
to = os.environ['TO']
count = int(os.environ['COUNT'])
s = open(path, encoding='utf-8').read()
if frm not in s:
    sys.exit(3)
if count < 0:
    # Every occurrence: a lock that is only removed in one place still serializes
    # the writers that take it, so a partial removal would not break the invariant.
    if s.count(frm) < 2:
        sys.exit(4)
    s = s.replace(frm, to)
else:
    s = s.replace(frm, to, count)
open(path, 'w', encoding='utf-8').write(s)
PYEOF
  local rc=$?
  if [ "$rc" -ne 0 ]; then
    echo "SETUP FAILED   $name   (the mutation was not applied, exit code $rc)"
    return
  fi
  # The mutation must actually be in the file, otherwise the tests would run against
  # the unmodified production code and the mutation would look like it was missed.
  if ! grep -qF "$to" "$target"; then
    echo "SETUP FAILED   $name   (the mutation is not in the source file)"
    return
  fi
  local log
  log=$(mktemp)
  run_tests "$log"
  if assert_module_ran "$log"; then
    report "$name" "$log"
  fi
  rm -f "$log"
}

echo "=== baseline ==="
BASE_LOG=$(mktemp)
run_tests "$BASE_LOG"
if assert_module_ran "$BASE_LOG"; then
  report "baseline (expect MISSED)" "$BASE_LOG"
else
  echo "the baseline did not run; install the dependencies first"
fi
rm -f "$BASE_LOG"
echo

echo "=== mutation 1: the bucket is presented before the general list ==="
mutate "merge order" \
  "if (bucketEntry.position < generalEntry.position) {" \
  "if (bucketEntry.position <= generalEntry.position + 1000) {"
echo

echo "=== mutation 2: the bucket key is not trimmed ==="
mutate "bucket key trimming" \
  "return condition.getParamValue().trim();" \
  "return condition.getParamValue();"
echo

echo "=== mutation 3: a selector of any type is bucketed ==="
mutate "CUSTOM_FLOW boundary" \
  "if (!Objects.equals(selector.getType(), SelectorTypeEnum.CUSTOM_FLOW.getCode())) {" \
  "if (false) {"
echo

echo "=== mutation 4: an OR-mode selector is bucketed ==="
mutate "OR mode boundary" \
  "if (!MatchModeEnum.match(selector.getMatchMode(), MatchModeEnum.AND)) {" \
  "if (false) {"
echo

echo "=== mutation 5: the request value is trimmed ==="
mutate "request value trimming" \
  "return ParameterDataFactory.builderData(paramType, paramName, exchange);" \
  "final String raw = ParameterDataFactory.builderData(paramType, paramName, exchange); return null == raw ? raw : raw.trim();"
echo

echo "=== mutation 6: the selector write path is not serialized ==="
mutate "write path serialization" \
  "synchronized (SELECTOR_WRITE_LOCK) {" \
  "if (true) {" "$CACHE" -1
echo

restore
echo
echo "=== restored ==="
