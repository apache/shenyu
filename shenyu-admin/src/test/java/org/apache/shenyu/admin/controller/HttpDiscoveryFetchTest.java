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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.listener.ConfigDataCache;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.model.vo.NamespaceVO;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.NamespaceService;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.springframework.test.web.servlet.ResultActions;
import org.springframework.test.web.servlet.request.MockHttpServletRequestBuilder;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.Objects;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.header;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

class HttpDiscoveryFetchTest {

    @ParameterizedTest
    @CsvSource({"false,compact-v1,false", "true,,false", "true,compact-v2,false", "true,compact-v1,true"})
    void negotiatesOnlyTheRequestedDiscoveryRepresentation(final boolean enabled, final String capability, final boolean compact) throws Exception {
        HttpSyncProperties properties = new HttpSyncProperties();
        properties.setCompactDiscoveryPayload(enabled);
        String json = """
                [{"namespaceId":"test","pluginName":"divide","selectorId":"selector","selectorName":"orders","discoveryHandlerId":"handler","upstreamDataList":[
                {"id":"row","protocol":"http://","url":"localhost:8080","weight":7,"dateCreated":"2026-01-02 10:20:30",
                 "props":"{\\"zone\\":\\"east\\"}"}]}]
                """;
        HttpLongPollingDataChangedListener listener = new HttpLongPollingDataChangedListener(properties) {
            @Override
            protected ConfigDataCache getOrLoadCache(final ConfigGroupEnum group, final String namespace) {
                return new ConfigDataCache(group.name(), group == ConfigGroupEnum.DISCOVER_UPSTREAM ? json : "[]", "original", 41L, namespace);
            }
        };
        try {
            NamespaceService namespaces = mock(NamespaceService.class);
            when(namespaces.findByNamespaceId("test")).thenReturn(new NamespaceVO());
            MachineAccessPolicy access = mock(MachineAccessPolicy.class);
            ConfigController controller = new ConfigController(listener, namespaces, access);
            MockHttpServletRequestBuilder request = get("/configs/fetch")
                    .param("groupKeys", "DISCOVER_UPSTREAM", "RULE").param("namespaceId", "test");
            if (Objects.nonNull(capability)) {
                request.header(Constants.X_SHENYU_DISCOVERY_PAYLOAD, capability);
            }
            String entry = "$.data.DISCOVER_UPSTREAM.data[0]";
            ResultActions response = MockMvcBuilders.standaloneSetup(controller).build().perform(request)
                    .andExpect(status().isOk())
                    .andExpect(header().stringValues("Vary", Constants.X_SHENYU_DISCOVERY_PAYLOAD))
                    .andExpect(jsonPath("$.data.DISCOVER_UPSTREAM.md5").value("original"))
                    .andExpect(jsonPath("$.data.DISCOVER_UPSTREAM.lastModifyTime").value(41))
                    .andExpect(jsonPath("$.data.RULE.data").isEmpty())
                    .andExpect(jsonPath(entry + ".namespaceId").value("test"))
                    .andExpect(jsonPath(entry + ".pluginName").value("divide"))
                    .andExpect(jsonPath(entry + ".selectorName").value("orders"))
                    .andExpect(jsonPath(entry + ".upstreamDataList[0].protocol").value("http://"))
                    .andExpect(jsonPath(entry + ".upstreamDataList[0].url").value("localhost:8080"))
                    .andExpect(jsonPath(entry + ".upstreamDataList[0].props").value("{\"zone\":\"east\"}"))
                    .andExpect(jsonPath(entry + ".selectorId").value("selector"))
                    .andExpect(jsonPath(entry + ".upstreamDataList[0].weight").value(7));
            if (compact) {
                response.andExpect(jsonPath(entry + ".discoveryHandlerId").doesNotHaveJsonPath())
                        .andExpect(jsonPath(entry + ".upstreamDataList[0].id").doesNotHaveJsonPath());
            } else {
                response.andExpect(jsonPath(entry + ".discoveryHandlerId").value("handler"))
                        .andExpect(jsonPath(entry + ".upstreamDataList[0].id").value("row"));
            }
            verify(access).requireSync("test");
        } finally {
            listener.destroy();
        }
    }
}
