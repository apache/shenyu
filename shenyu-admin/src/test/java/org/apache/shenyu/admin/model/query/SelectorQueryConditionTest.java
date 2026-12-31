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

package org.apache.shenyu.admin.model.query;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;

class SelectorQueryConditionTest {

    @ParameterizedTest
    @CsvSource({"orders!draft, orders, draft", "!draft, '', draft", "orders, orders, ''", "orders!draft!old, orders, draft!old"})
    void splitsKeywordAtFirstExclusionMarker(final String input, final String keyword, final String excluded) {
        SelectorQueryCondition condition = new SelectorQueryCondition();
        condition.setKeyword(input);
        condition.init();
        assertEquals(keyword, condition.getKeyword());
        assertEquals(excluded, condition.getExcluded());
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = "   ")
    void skipsParsingBlankKeywords(final String keyword) {
        SelectorQueryCondition condition = new SelectorQueryCondition();
        condition.setKeyword(keyword);
        condition.init();
        assertEquals(keyword, condition.getKeyword());
        assertNull(condition.getExcluded());
    }

    @Test
    void ignoresUserIdInRequestAndResponseJson() throws Exception {
        ObjectMapper mapper = new ObjectMapper();
        SelectorQueryCondition condition = mapper.readValue("{\"userId\":\"other\",\"keyword\":\"orders\"}", SelectorQueryCondition.class);
        assertNull(condition.getUserId());
        assertEquals("orders", condition.getKeyword());

        condition.setUserId("current");
        assertFalse(mapper.valueToTree(condition).has("userId"));
    }
}
