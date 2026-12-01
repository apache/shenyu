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

package org.apache.shenyu.admin.listener.websocket;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.PluginEnum;

import java.util.List;
import java.util.Objects;
import java.util.function.Predicate;
import java.util.stream.Collectors;

/**
 * Keep unpublished Rewrite selector and rule rows out of every raw WebSocket delivery.
 */
final class NamespaceRevisionDraftFilter {

    private NamespaceRevisionDraftFilter() {
    }

    static <T> List<T> visible(final ConfigGroupEnum group, final String namespaceId, final List<T> rows, final Predicate<String> isManaged) {
        if (group != ConfigGroupEnum.SELECTOR && group != ConfigGroupEnum.RULE || Objects.isNull(rows) || rows.isEmpty()) {
            return rows;
        }
        if (rows.stream().noneMatch(NamespaceRevisionDraftFilter::isRewrite) || !isManaged.test(namespaceId)) {
            return rows;
        }
        return rows.stream().filter(row -> !isRewrite(row)).collect(Collectors.toList());
    }

    private static boolean isRewrite(final Object row) {
        if (row instanceof SelectorData) {
            return PluginEnum.REWRITE.getName().equals(((SelectorData) row).getPluginName());
        }
        return row instanceof RuleData && PluginEnum.REWRITE.getName().equals(((RuleData) row).getPluginName());
    }
}
