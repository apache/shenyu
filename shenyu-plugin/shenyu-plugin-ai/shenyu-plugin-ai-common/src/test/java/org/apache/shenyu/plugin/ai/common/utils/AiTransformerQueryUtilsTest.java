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

package org.apache.shenyu.plugin.ai.common.utils;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiTransformerQueryUtils}.
 */
public final class AiTransformerQueryUtilsTest {

    @Test
    void maskOnlyCredentialLikeParameters() {
        assertEquals("access_token=***&page=2&keyword=red%20shoes",
                AiTransformerQueryUtils.redactSensitiveQuery("access_token=query-secret&page=2&keyword=red%20shoes"));
        assertEquals("api_key=***&X-Amz-Signature=***",
                AiTransformerQueryUtils.redactSensitiveQuery("api_key=hidden&X-Amz-Signature=abc"));
        assertEquals("", AiTransformerQueryUtils.redactSensitiveQuery(""));
        // Valueless parameters carry no secret and must not be replaced by the placeholder.
        assertEquals("debug&access_token=***&page=2&api_key",
                AiTransformerQueryUtils.redactSensitiveQuery("debug&access_token=secret&page=2&api_key"));
        assertEquals("debug", AiTransformerQueryUtils.redactSensitiveQuery("debug"));
    }

    @Test
    void restoreValuesTheModelEchoedAsMasked() {
        assertEquals("access_token=secret&page=2",
                AiTransformerQueryUtils.restoreRedactedQueryValues("access_token=***&page=2", "access_token=secret&page=2"));
        // A value without the mask is forwarded as the model wrote it.
        assertEquals("page=3", AiTransformerQueryUtils.restoreRedactedQueryValues("page=3", "page=2"));
        // A masked parameter absent from the original query has nothing to restore.
        assertEquals("missing=***", AiTransformerQueryUtils.restoreRedactedQueryValues("missing=***", "page=2"));
        assertEquals("page=2", AiTransformerQueryUtils.restoreRedactedQueryValues("page=2", null));
        // Valueless parameters are forwarded unchanged when the model echoes them.
        assertEquals("debug&access_token=secret&page=2",
                AiTransformerQueryUtils.restoreRedactedQueryValues("debug&access_token=***&page=2",
                        "debug&access_token=secret&page=2"));
        assertEquals("debug&api_key",
                AiTransformerQueryUtils.restoreRedactedQueryValues("debug&api_key", "debug&api_key"));
    }

    @Test
    void classifySensitiveParameterNames() {
        assertTrue(AiTransformerQueryUtils.isSensitiveParameter("access_token"));
        assertTrue(AiTransformerQueryUtils.isSensitiveParameter("api-key"));
        assertTrue(AiTransformerQueryUtils.isSensitiveParameter("X-Amz-Signature"));
        assertTrue(AiTransformerQueryUtils.isSensitiveParameter("key"));
        assertTrue(AiTransformerQueryUtils.isSensitiveParameter("Auth"));
        assertFalse(AiTransformerQueryUtils.isSensitiveParameter("keyword"));
        assertFalse(AiTransformerQueryUtils.isSensitiveParameter("page"));
        assertFalse(AiTransformerQueryUtils.isSensitiveParameter("sort"));
    }
}
