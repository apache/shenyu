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

package org.apache.shenyu.plugin.ai.common.config;

import org.apache.shenyu.common.dto.convert.rule.AiEvaluationRouteConfig;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The request-local config copy must not share mutating route DTOs with the
 * cached selector handle.
 */
class AiCommonConfigTest {

    @Test
    void onlyAnExplicitBlankProtocolOptsIntoDetection() {
        AiCommonConfig config = new AiCommonConfig();
        assertEquals("openai-chat", config.getProtocol());

        AiCommonConfig overlay = new AiCommonConfig();
        overlay.setProtocol(null);
        assertEquals("openai-chat", config.mergeWith(overlay).getProtocol());
        overlay.setProtocol("");
        assertEquals("", config.mergeWith(overlay).getProtocol());
    }

    @Test
    void copyConstructorDoesNotShareTheEvaluationRouteSwitch() {
        AiEvaluationRouteConfig route = new AiEvaluationRouteConfig();
        route.setEnabled(true);
        route.setSampleRate("0.5");
        AiCommonConfig original = new AiCommonConfig();
        original.setEvaluation(route);

        AiCommonConfig copy = new AiCommonConfig(original);

        assertNotSame(original.getEvaluation(), copy.getEvaluation());
        original.getEvaluation().setEnabled(false);
        original.getEvaluation().setSampleRate("0");
        assertTrue(copy.getEvaluation().getEnabled());
        assertEquals("0.5", copy.getEvaluation().getSampleRate());
    }
}
