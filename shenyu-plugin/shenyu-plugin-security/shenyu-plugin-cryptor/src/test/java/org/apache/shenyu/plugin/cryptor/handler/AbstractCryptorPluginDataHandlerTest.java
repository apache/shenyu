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

package org.apache.shenyu.plugin.cryptor.handler;

import com.google.gson.JsonSyntaxException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test case for {@link AbstractCryptorPluginDataHandler}.
 *
 * <p>The handle cache is shared by every cryptor plugin of the gateway, so each test only uses the
 * entries of its own selector and rule and removes them again.</p>
 */
class AbstractCryptorPluginDataHandlerTest {

    private static final String SELECTOR_ID = "cryptor-data-handler-selector";

    private static final String RULE_ID = "cryptor-data-handler-rule";

    private static final String SELECTOR_HANDLE_KEY = CacheKeyUtils.INST.getKey(SELECTOR_ID, Constants.DEFAULT_RULE);

    private static final String RULE_HANDLE_KEY = CacheKeyUtils.INST.getKey(SELECTOR_ID, RULE_ID);

    private final CommonHandleCache<String, CryptorRuleHandler> cache = AbstractCryptorPluginDataHandler.CACHED_HANDLE.get();

    private final AbstractCryptorPluginDataHandler handler = new CryptorRequestPluginDataHandler();

    @AfterEach
    void removeCachedHandles() {
        cache.removeHandle(SELECTOR_HANDLE_KEY);
        cache.removeHandle(RULE_HANDLE_KEY);
    }

    @Test
    void shouldCacheAnEmptyHandleForASelectorWhichIsNotContinued() {
        handler.handlerSelector(selector(false));

        assertEmptyHandle(cache.obtainHandle(SELECTOR_HANDLE_KEY));
    }

    @Test
    void shouldCacheNothingForASelectorWhichContinuesToItsRules() {
        handler.handlerSelector(selector(true));

        assertNull(cache.obtainHandle(SELECTOR_HANDLE_KEY));
    }

    @Test
    void shouldRemoveTheHandleOfASelector() {
        handler.handlerSelector(selector(false));

        handler.removeSelector(selector(false));

        assertNull(cache.obtainHandle(SELECTOR_HANDLE_KEY));
    }

    @Test
    void shouldCacheTheHandleOfARule() {
        handler.handlerRule(rule(json(handle("aes", "decrypt", "name"))));

        CryptorRuleHandler cached = cache.obtainHandle(RULE_HANDLE_KEY);
        assertEquals("aes", cached.getStrategyName());
        assertEquals("decrypt", cached.getWay());
        assertEquals("name", cached.getFieldNames());
        assertEquals("field", cached.getMapType());
        assertEquals("decrypt-key", cached.getDecryptKey());
        assertEquals("encrypt-key", cached.getEncryptKey());
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = " ")
    void shouldCacheNothingForARuleWithoutAHandle(final String handle) {
        handler.handlerRule(rule(handle));

        assertNull(cache.obtainHandle(RULE_HANDLE_KEY));
    }

    @Test
    void shouldReplaceTheHandleWhenTheRuleIsUpdated() {
        handler.handlerRule(rule(json(handle("aes", "encrypt", "name"))));
        CryptorRuleHandler first = cache.obtainHandle(RULE_HANDLE_KEY);

        handler.handlerRule(rule(json(handle("rsa", "decrypt", "other"))));

        CryptorRuleHandler second = cache.obtainHandle(RULE_HANDLE_KEY);
        assertNotSame(first, second);
        assertEquals("rsa", second.getStrategyName());
        assertEquals("decrypt", second.getWay());
        assertEquals("other", second.getFieldNames());
    }

    @Test
    void shouldRemoveTheHandleOfARule() {
        handler.handlerRule(rule(json(handle("aes", "decrypt", "name"))));

        handler.removeRule(rule(null));

        assertNull(cache.obtainHandle(RULE_HANDLE_KEY));
    }

    @Test
    void shouldKeepTheHandleOfASelectorApartFromTheHandleOfItsRule() {
        handler.handlerSelector(selector(false));
        handler.handlerRule(rule(json(handle("aes", "decrypt", "name"))));
        assertEmptyHandle(cache.obtainHandle(SELECTOR_HANDLE_KEY));
        assertEquals("aes", cache.obtainHandle(RULE_HANDLE_KEY).getStrategyName());

        handler.removeRule(rule(null));

        assertNull(cache.obtainHandle(RULE_HANDLE_KEY));
        assertEmptyHandle(cache.obtainHandle(SELECTOR_HANDLE_KEY));
    }

    @Test
    void shouldKeepThePreviousHandleWhenAnUpdateIsNotJson() {
        handler.handlerRule(rule(json(handle("aes", "decrypt", "name"))));
        CryptorRuleHandler previous = cache.obtainHandle(RULE_HANDLE_KEY);

        assertThrows(JsonSyntaxException.class, () -> handler.handlerRule(rule("{not-json")));

        assertSame(previous, cache.obtainHandle(RULE_HANDLE_KEY));
    }

    private static void assertEmptyHandle(final CryptorRuleHandler handle) {
        assertNotNull(handle);
        assertNull(handle.getStrategyName());
        assertNull(handle.getWay());
        assertNull(handle.getFieldNames());
        assertNull(handle.getDecryptKey());
        assertNull(handle.getEncryptKey());
    }

    private static String json(final CryptorRuleHandler handle) {
        return GsonUtils.getInstance().toJson(handle);
    }

    private static CryptorRuleHandler handle(final String strategyName, final String way, final String fieldNames) {
        CryptorRuleHandler handle = CryptorRuleHandler.newInstance();
        handle.setStrategyName(strategyName);
        handle.setWay(way);
        handle.setFieldNames(fieldNames);
        handle.setMapType("field");
        handle.setDecryptKey("decrypt-key");
        handle.setEncryptKey("encrypt-key");
        return handle;
    }

    private static RuleData rule(final String handle) {
        RuleData ruleData = new RuleData();
        ruleData.setId(RULE_ID);
        ruleData.setSelectorId(SELECTOR_ID);
        ruleData.setHandle(handle);
        return ruleData;
    }

    private static SelectorData selector(final boolean continued) {
        SelectorData selectorData = new SelectorData();
        selectorData.setId(SELECTOR_ID);
        selectorData.setContinued(continued);
        return selectorData;
    }
}
