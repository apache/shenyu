/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.shenyu.web.diagnostics;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;

import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Arrays;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;

/** Bounded, order-sensitive cache projection. Local IDs only resolve parent membership. */
final class LifecycleCacheSummary {

    private static final String COMPLETE_KEY = "complete";

    private static final String INPUT_LIMIT = "INPUT_LIMIT";

    private static final String CHANGED_DURING_COLLECTION = "CHANGED_DURING_COLLECTION";

    private static final String INCONSISTENT_CACHE = "INCONSISTENT_CACHE";

    private static final int CHUNK_SIZE = 4096;

    private static final byte BOOLEAN_FALSE = 3;

    private static final byte STRING = 4;

    private static final int ROW_LIMIT = 4096;

    private static final int CONDITION_LIMIT = 16384;

    private static final int BYTE_LIMIT = 4 * 1024 * 1024;

    private static final String VERSION = "legacy-cache-v1";

    private final BaseDataCache cache = BaseDataCache.getInstance();

    private final MessageDigest digest = sha256();

    private final DiagnosticBudget budget;

    private final Set<String> parents = new HashSet<>();

    private int plugins;

    private int selectors;

    private int rules;

    private int conditions;

    private int bytes;

    LifecycleCacheSummary(final DiagnosticBudget budget) {
        this.budget = budget;
    }

    Map<String, Object> collect(final ConfigLifecycleEvidence evidence) {
        long stamp = evidence.stamp();
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("atomicSnapshot", false);
        result.put("projection", VERSION);
        try {
            check(stamp >= 0, CHANGED_DURING_COLLECTION);
            write(VERSION);
            project();
            check(stamp == evidence.stamp(), CHANGED_DURING_COLLECTION);
            result.put(COMPLETE_KEY, true);
            result.put("aggregateDigest", "sha256:" + HexFormat.of().formatHex(digest.digest()));
        } catch (RuntimeException ex) {
            result.put(COMPLETE_KEY, false);
            result.put("reason", ex instanceof Incomplete ? ex.getMessage() : INCONSISTENT_CACHE);
        }
        boolean complete = Boolean.TRUE.equals(result.get(COMPLETE_KEY));
        if (complete || plugins + selectors + rules > 0) {
            Map<String, Integer> rowCounts = new LinkedHashMap<>();
            rowCounts.put("PLUGIN", plugins);
            rowCounts.put("SELECTOR", selectors);
            rowCounts.put("RULE", rules);
            result.put(complete ? "counts" : "partialCounts", rowCounts);
        }
        return result;
    }

    private void project() {
        Map<String, PluginData> pluginMap = cache.getPluginMap();
        Map<String, List<SelectorData>> selectorMap = cache.getSelectorMap();
        Map<String, List<RuleData>> ruleMap = cache.getRuleMap();
        Map<byte[], String> names = new TreeMap<>((left, right) -> {
            check(!budget.shouldStop(), "BUDGET");
            return Arrays.compareUnsigned(left, right);
        });
        int buckets = 0;
        for (Set<String> keys : List.of(pluginMap.keySet(), selectorMap.keySet())) {
            for (String name : keys) {
                check(++buckets <= ROW_LIMIT && name.length() <= CHUNK_SIZE, "BUCKET_LIMIT");
                byte[] key = name.getBytes(StandardCharsets.UTF_8);
                bytes += key.length;
                check(bytes <= BYTE_LIMIT, INPUT_LIMIT);
                names.put(key, name);
            }
        }
        projectRows(names, pluginMap, selectorMap, ruleMap);
        for (String id : ruleMap.keySet()) {
            check(++buckets <= ROW_LIMIT && id.length() <= CHUNK_SIZE && parents.contains(id), "UNKNOWN_PARENT");
        }
        check(pluginMap == cache.getPluginMap() && selectorMap == cache.getSelectorMap()
                && ruleMap == cache.getRuleMap(), CHANGED_DURING_COLLECTION);
    }

    private void projectRows(final Map<byte[], String> names, final Map<String, PluginData> pluginMap,
                             final Map<String, List<SelectorData>> selectorMap, final Map<String, List<RuleData>> ruleMap) {
        for (String name : names.values()) {
            PluginData plugin = pluginMap.get(name);
            if (Objects.nonNull(plugin)) {
                check(name.equals(plugin.getName()), INCONSISTENT_CACHE);
                plugins++;
                write("PLUGIN", name, plugin.getRole(), plugin.getEnabled(), plugin.getSort());
                content(plugin.getConfig());
            }
            int position = 0;
            for (SelectorData selector : selectorMap.getOrDefault(name, List.of())) {
                check(name.equals(selector.getPluginName()), INCONSISTENT_CACHE);
                selector(selector, position++, ruleMap);
            }
        }
    }

    private void selector(final SelectorData data, final int position, final Map<String, List<RuleData>> ruleMap) {
        selectors++;
        check(Objects.nonNull(data.getId()) && data.getId().length() <= CHUNK_SIZE && parents.add(data.getId()), "AMBIGUOUS_PARENT");
        write("SELECTOR", data.getPluginName(), data.getName(), data.getEnabled(), data.getSort(),
                data.getType(), data.getContinued(), data.getMatchMode(), data.getMatchRestful(), data.getLogged());
        content(data.getHandle());
        conditions(data.getConditionList());
        for (RuleData rule : ruleMap.getOrDefault(data.getId(), List.of())) {
            rules++;
            check(data.getId().equals(rule.getSelectorId()) && Objects.equals(rule.getPluginName(), data.getPluginName()), INCONSISTENT_CACHE);
            write("RULE", rule.getPluginName(), position, rule.getName(), rule.getEnabled(), rule.getSort(),
                    rule.getMatchMode(), rule.getMatchRestful(), rule.getLogged());
            content(rule.getHandle());
            conditions(rule.getConditionDataList());
        }
    }

    private void conditions(final List<ConditionData> list) {
        if (Objects.isNull(list)) {
            write(-1);
            return;
        }
        write(list.size());
        for (ConditionData condition : list) {
            check(++conditions <= CONDITION_LIMIT, "CONDITION_LIMIT");
            write(condition.getParamType(), condition.getOperator(), condition.getParamName(), condition.getParamValue());
        }
    }

    private void write(final Object... fields) {
        check(plugins + selectors + rules <= ROW_LIMIT, "ROW_LIMIT");
        for (Object field : fields) {
            if (Objects.isNull(field)) {
                digest.update((byte) 0);
            } else if (field instanceof Integer number) {
                digest.update((byte) 1);
                digest.update(ByteBuffer.allocate(Integer.BYTES).putInt(number).array());
            } else if (field instanceof Boolean flag) {
                digest.update((byte) (flag ? 2 : BOOLEAN_FALSE));
            } else {
                digest.update(STRING);
                text(digest, field.toString(), true);
            }
        }
    }

    private void content(final String value) {
        if (Objects.isNull(value)) {
            digest.update((byte) 0);
        } else {
            digest.update((byte) 1);
            MessageDigest inner = sha256();
            text(inner, value, false);
            digest.update(inner.digest());
        }
    }

    private void text(final MessageDigest target, final String value, final boolean prefixLength) {
        check(value.length() <= BYTE_LIMIT - bytes, INPUT_LIMIT);
        if (prefixLength) {
            int length = chunks(value, null);
            target.update(ByteBuffer.allocate(Integer.BYTES).putInt(length).array());
        }
        bytes += chunks(value, target);
    }

    private int chunks(final String value, final MessageDigest target) {
        int length = 0;
        for (int start = 0; start < value.length();) {
            int end = Math.min(start + CHUNK_SIZE, value.length());
            if (end < value.length() && Character.isHighSurrogate(value.charAt(end - 1))) {
                end--;
            }
            byte[] chunk = value.substring(start, end).getBytes(StandardCharsets.UTF_8);
            length += chunk.length;
            check(bytes + length <= BYTE_LIMIT, INPUT_LIMIT);
            if (Objects.nonNull(target)) {
                target.update(chunk);
            }
            start = end;
        }
        return length;
    }

    private void check(final boolean valid, final String reason) {
        if (!valid || budget.shouldStop()) {
            throw new Incomplete(valid ? "BUDGET" : reason);
        }
    }

    private static MessageDigest sha256() {
        try {
            return MessageDigest.getInstance("SHA-256");
        } catch (NoSuchAlgorithmException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private static final class Incomplete extends RuntimeException {

        private static final long serialVersionUID = 1L;

        Incomplete(final String reason) {
            super(reason);
        }
    }
}
