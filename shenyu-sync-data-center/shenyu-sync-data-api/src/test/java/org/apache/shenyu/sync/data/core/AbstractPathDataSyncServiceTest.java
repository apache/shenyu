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

package org.apache.shenyu.sync.data.core;

import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.util.ArrayList;
import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

@ExtendWith(MockitoExtension.class)
public class AbstractPathDataSyncServiceTest {

    @Mock
    private PluginDataSubscriber pluginDataSubscriber;

    @Mock
    private MetaDataSubscriber metaDataSubscriber;

    @Mock
    private AuthDataSubscriber authDataSubscriber;

    @Mock
    private ProxySelectorDataSubscriber proxySelectorDataSubscriber;

    @Mock
    private DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber;

    private AbstractPathDataSyncService pathDataSyncService;

    @BeforeEach
    public void setUp() {

        List<AuthDataSubscriber> authDataSubscribers = new ArrayList<>();
        authDataSubscribers.add(authDataSubscriber);

        pathDataSyncService = new AbstractPathDataSyncServiceImpl(
                pluginDataSubscriber,
                List.of(metaDataSubscriber),
                authDataSubscribers,
                List.of(proxySelectorDataSubscriber),
                List.of(discoveryUpstreamDataSubscriber)
        );
    }

    @Test
    public void registryRowsRetainNamespaceAndAuthoritativeReadProvenance() {
        String root = "/alpha" + DefaultPathConstants.PLUGIN_PARENT;
        String key = root + "/aiPrompt";
        String json = "{\"name\":\"aiPrompt\",\"namespaceId\":\"alpha\",\"promptRegistry\":\"frame\"}";
        pathDataSyncService.event("/alpha", key, json, root, AbstractPathDataSyncService.EventType.INITIAL);
        verify(pluginDataSubscriber).onPluginSnapshotRow(any());
        pathDataSyncService.event("/alpha", key, json, root, AbstractPathDataSyncService.EventType.PUT);
        verify(pluginDataSubscriber).onSubscribe(any());
        assertThrows(IllegalArgumentException.class, () -> pathDataSyncService.event("/alpha", key,
                json.replace("alpha", "another"), root, AbstractPathDataSyncService.EventType.INITIAL));
        pathDataSyncService.event("/alpha", key, null, root, AbstractPathDataSyncService.EventType.DELETE);
        ArgumentCaptor<PluginData> removed = ArgumentCaptor.forClass(PluginData.class);
        verify(pluginDataSubscriber).unSubscribe(removed.capture());
        assertEquals("alpha", removed.getValue().getNamespaceId());
    }

    @Test
    public void testUnCacheAuthData() {

        String jsonData = "{\"appKey\":\"testApp\"}";

        pathDataSyncService.cacheAuthData(GsonUtils.getInstance().fromJson(jsonData, AppAuthData.class));
        pathDataSyncService.unCacheAuthData("/namespace/auths/testApp");

        verify(authDataSubscriber).unSubscribe(any());
    }

    @Test
    public void testUnCacheDiscoveryUpstreamData() {
        pathDataSyncService.event("/default", "/default/shenyu/discoveryUpstream/divide/selector-id", null,
                "/default/shenyu/discoveryUpstream", AbstractPathDataSyncService.EventType.DELETE);

        ArgumentCaptor<DiscoveryUpstreamKey> captor = ArgumentCaptor.forClass(DiscoveryUpstreamKey.class);
        verify(discoveryUpstreamDataSubscriber).unSubscribe(captor.capture());
        assertEquals("divide", captor.getValue().pluginName());
        assertEquals("selector-id", captor.getValue().selectorId());
    }

    @Test
    public void testDiscoveryUpstreamHandlerEvent() {

        String namespaceId = "/namespace";
        String registerPath = namespaceId + DefaultPathConstants.DISCOVERY_UPSTREAM;
        String updatePath = registerPath + "/divide/testSelectorId";
        String jsonData = "{\"pluginName\":\"divide\",\"selectorId\":\"testSelectorId\",\"selectorName\":\"testSelector\"}";

        pathDataSyncService.event(namespaceId, updatePath, jsonData, registerPath, AbstractPathDataSyncService.EventType.PUT);
        verify(discoveryUpstreamDataSubscriber).onSubscribe(any());

        pathDataSyncService.event(namespaceId, updatePath, null, registerPath, AbstractPathDataSyncService.EventType.DELETE);
        ArgumentCaptor<DiscoveryUpstreamKey> captor = ArgumentCaptor.forClass(DiscoveryUpstreamKey.class);
        verify(discoveryUpstreamDataSubscriber).unSubscribe(captor.capture());
        assertEquals("divide", captor.getValue().pluginName());
        assertEquals("testSelectorId", captor.getValue().selectorId());
    }


    @Test
    public void testRuleDeleteWithMalformedKeyIsSkipped() {
        // a rule leaf without the {selectorId}-{ruleId} pair must be skipped, not throw
        // IndexOutOfBoundsException from list.get(1) inside the sync listener
        assertDoesNotThrow(() -> pathDataSyncService.event("/default",
                "/default/shenyu/rule/divide/onlyone", null,
                "/default/shenyu/rule", AbstractPathDataSyncService.EventType.DELETE));
        verify(pluginDataSubscriber, never()).unRuleSubscribe(any());
    }

    @Test
    public void testProxySelectorEventsPreserveIdAndName() {
        String namespace = "/namespace";
        String registerPath = namespace + DefaultPathConstants.PROXY_SELECTOR;
        String updatePath = registerPath + "/tcp/selector-id";
        String json = "{\"id\":\"selector-id\",\"name\":\"listener-name\",\"pluginName\":\"tcp\"}";

        pathDataSyncService.event(namespace, updatePath, json, registerPath, AbstractPathDataSyncService.EventType.PUT);
        ArgumentCaptor<ProxySelectorData> added = ArgumentCaptor.forClass(ProxySelectorData.class);
        verify(proxySelectorDataSubscriber).onSubscribe(added.capture());
        assertEquals("selector-id", added.getValue().getId());
        assertEquals("listener-name", added.getValue().getName());

        pathDataSyncService.event(namespace, updatePath, null, registerPath, AbstractPathDataSyncService.EventType.DELETE);
        ArgumentCaptor<ProxySelectorData> deleted = ArgumentCaptor.forClass(ProxySelectorData.class);
        verify(proxySelectorDataSubscriber).unSubscribe(deleted.capture());
        assertEquals("selector-id", deleted.getValue().getId());
        assertEquals("tcp", deleted.getValue().getPluginName());
    }

    @Test
    public void testProxySelectorPutWithNullOrBlankDataIsSkipped() {
        String namespace = "/namespace";
        String registerPath = namespace + DefaultPathConstants.PROXY_SELECTOR;
        String updatePath = registerPath + "/tcp/selector-id";

        assertDoesNotThrow(() -> pathDataSyncService.event(
                namespace, updatePath, null, registerPath, AbstractPathDataSyncService.EventType.PUT));
        assertDoesNotThrow(() -> pathDataSyncService.event(
                namespace, updatePath, "", registerPath, AbstractPathDataSyncService.EventType.PUT));
        assertDoesNotThrow(() -> pathDataSyncService.event(
                namespace, updatePath, "   ", registerPath, AbstractPathDataSyncService.EventType.PUT));
        assertDoesNotThrow(() -> pathDataSyncService.event(
                namespace, updatePath, "null", registerPath, AbstractPathDataSyncService.EventType.PUT));

        verify(proxySelectorDataSubscriber, never()).onSubscribe(any());
    }

    @Test
    public void testProxySelectorPutWithEmptyJsonObjectStillCachesWithPathIdentity() {
        String namespace = "/namespace";
        String registerPath = namespace + DefaultPathConstants.PROXY_SELECTOR;
        String updatePath = registerPath + "/tcp/selector-id";

        pathDataSyncService.event(namespace, updatePath, "{}", registerPath, AbstractPathDataSyncService.EventType.PUT);

        ArgumentCaptor<ProxySelectorData> captor = ArgumentCaptor.forClass(ProxySelectorData.class);
        verify(proxySelectorDataSubscriber).onSubscribe(captor.capture());
        assertEquals("selector-id", captor.getValue().getId());
        assertEquals("tcp", captor.getValue().getPluginName());
    }

    @Test
    public void testProxySelectorPutValidPayloadAfterSkippedStillCaches() {
        String namespace = "/namespace";
        String registerPath = namespace + DefaultPathConstants.PROXY_SELECTOR;
        String updatePath = registerPath + "/tcp/selector-id";

        assertDoesNotThrow(() -> pathDataSyncService.event(
                namespace, updatePath, null, registerPath, AbstractPathDataSyncService.EventType.PUT));
        verify(proxySelectorDataSubscriber, never()).onSubscribe(any());

        String json = "{\"name\":\"listener-name\"}";
        pathDataSyncService.event(namespace, updatePath, json, registerPath, AbstractPathDataSyncService.EventType.PUT);

        ArgumentCaptor<ProxySelectorData> captor = ArgumentCaptor.forClass(ProxySelectorData.class);
        verify(proxySelectorDataSubscriber).onSubscribe(captor.capture());
        assertEquals("selector-id", captor.getValue().getId());
        assertEquals("tcp", captor.getValue().getPluginName());
        assertEquals("listener-name", captor.getValue().getName());
    }

    @Test
    public void testMetadataDeleteRemovesThePathWithAndWithoutTheSlashFlattenedIntoTheNodePath() {
        // the write side joins the metadata path to its node parent, which drops a leading slash, so
        // /http/test/findById and http/test/findById are both stored as this node
        String registerPath = "/namespace" + DefaultPathConstants.META_DATA;
        String updatePath = DefaultPathConstants.buildMetaDataPath("namespace", "/http/test/findById");

        pathDataSyncService.event("/namespace", updatePath, null, registerPath, AbstractPathDataSyncService.EventType.DELETE);

        ArgumentCaptor<MetaData> captor = ArgumentCaptor.forClass(MetaData.class);
        verify(metaDataSubscriber, times(2)).unSubscribe(captor.capture());
        assertEquals(List.of("http/test/findById", "/http/test/findById"),
                captor.getAllValues().stream().map(MetaData::getPath).collect(Collectors.toList()));
    }

    @Test
    public void testMetadataDeleteKeepsTheSingleDecodedPathOfAnEncodedNode() {
        String registerPath = "/namespace" + DefaultPathConstants.META_DATA;

        pathDataSyncService.event("/namespace", registerPath + "/%2Fhttp%2Ftest%2FfindById", null,
                registerPath, AbstractPathDataSyncService.EventType.DELETE);

        ArgumentCaptor<MetaData> captor = ArgumentCaptor.forClass(MetaData.class);
        verify(metaDataSubscriber).unSubscribe(captor.capture());
        assertEquals("/http/test/findById", captor.getValue().getPath());
    }

    @Test
    public void testMetadataDeleteWithMalformedPercentEscapeStillNotifiesSubscribers() {
        String registerPath = "/namespace" + DefaultPathConstants.META_DATA;
        List<String> malformedPaths = List.of("http/test/%", "http/test/%2", "http/test/bad%ZZ");

        for (String malformedPath : malformedPaths) {
            assertDoesNotThrow(() -> pathDataSyncService.event("/namespace", registerPath + "/" + malformedPath,
                    null, registerPath, AbstractPathDataSyncService.EventType.DELETE));
        }

        ArgumentCaptor<MetaData> captor = ArgumentCaptor.forClass(MetaData.class);
        verify(metaDataSubscriber, times(malformedPaths.size() * 2)).unSubscribe(captor.capture());
        List<String> expectedPaths = new ArrayList<>();
        for (String malformedPath : malformedPaths) {
            expectedPaths.add(malformedPath);
            expectedPaths.add("/" + malformedPath);
        }
        assertEquals(expectedPaths, captor.getAllValues().stream()
                .map(MetaData::getPath)
                .collect(Collectors.toList()));
    }

    // Mock implementation
    static class AbstractPathDataSyncServiceImpl extends AbstractPathDataSyncService {

        AbstractPathDataSyncServiceImpl(final PluginDataSubscriber pluginDataSubscriber,
                                               final List<MetaDataSubscriber> metaDataSubscribers,
                                               final List<AuthDataSubscriber> authDataSubscribers,
                                               final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                                               final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers) {

            super(pluginDataSubscriber, metaDataSubscribers, authDataSubscribers,
                    proxySelectorDataSubscribers, discoveryUpstreamDataSubscribers);
        }

        @Override
        public void event(
                final String namespaceId,
                final String updatePath,
                final String updateData,
                final String registerPath,
                final EventType eventType
        ) {

            super.event(namespaceId, updatePath, updateData, registerPath, eventType);
        }

        @Override
        public void close() throws Exception {
            // for test.
        }
    }

}
