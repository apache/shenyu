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

package org.apache.shenyu.plugin.base;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.handler.PluginSnapshotDataHandler;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class PromptRegistryLogTest {

    @Test
    void ordinaryAndSnapshotFailuresDoNotReportManifestOrConfigurationContents() {
        String sensitive = "private-template-and-variable";
        PluginData row = PluginData.builder().name("aiPrompt").namespaceId("edge").enabled(true).config(sensitive).build();
        row.setPromptRegistry(sensitive);
        PluginSnapshotDataHandler handler = mock(PluginSnapshotDataHandler.class);
        when(handler.pluginNamed()).thenReturn("aiPrompt");
        doThrow(new IllegalArgumentException(sensitive)).when(handler).handlerPlugin(row);
        doThrow(new IllegalArgumentException(sensitive)).when(handler).handlerPluginSnapshot(row);
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { },
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        try (LogCapture capture = LogCapture.attach(CommonPluginDataSubscriber.class)) {
            IllegalStateException push = assertThrows(IllegalStateException.class, () -> subscriber.onSubscribe(row));
            IllegalStateException snapshot = assertThrows(IllegalStateException.class, () -> subscriber.applyPluginDataSnapshot("edge", List.of(row)));
            assertFalse((capture.capturedText() + push + snapshot).contains(sensitive));
        }
    }
}
