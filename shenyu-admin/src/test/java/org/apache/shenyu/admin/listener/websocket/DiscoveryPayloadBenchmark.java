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

import com.sun.management.ThreadMXBean;
import org.apache.shenyu.admin.model.dto.DiscoverySyncPayload;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.WebsocketData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.lang.management.GarbageCollectorMXBean;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import java.util.Random;
import java.util.zip.GZIPOutputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Opt-in comparison of the Discovery MYSELF message before framing and after reassembly.
 */
@EnabledIfSystemProperty(named = "shenyu.discovery.benchmark", matches = "true")
class DiscoveryPayloadBenchmark {

    private static final int WARMUP_ROUNDS = 4;

    private static final int SAMPLE_ROUNDS = 8;

    private static final GsonUtils GSON = GsonUtils.getInstance();

    private static final ThreadMXBean THREAD = ManagementFactory.getPlatformMXBean(ThreadMXBean.class);

    private static final List<GarbageCollectorMXBean> COLLECTORS = ManagementFactory.getGarbageCollectorMXBeans();

    private static final String GROUP = ConfigGroupEnum.DISCOVER_UPSTREAM.name();

    private static final String EVENT = DataEventTypeEnum.MYSELF.name();

    @Test
    void compareSnapshots() throws IOException {
        assertTrue(THREAD.isCurrentThreadCpuTimeSupported() && THREAD.isThreadCpuTimeEnabled());
        assertTrue(THREAD.isThreadAllocatedMemorySupported() && THREAD.isThreadAllocatedMemoryEnabled());
        DiscoverySyncData empty = snapshot(0, 0);
        check(empty, false);
        check(empty, true);
        List<String> rows = new ArrayList<>();
        rows.add("upstreams,props,round,format,json_bytes,gzip_bytes,encode_ns,encode_cpu_ns,encode_alloc_bytes,"
                + "decode_ns,decode_cpu_ns,decode_alloc_bytes,gc_count");
        for (int count : List.of(1000, 10000)) {
            compare(snapshot(count, 0), "small", rows);
            compare(snapshot(count, 768), "large", rows);
        }
        Files.write(Path.of("target/discovery-payload.csv"), rows);
    }

    private void compare(final DiscoverySyncData source, final String props, final List<String> rows) throws IOException {
        String original = GSON.toJson(source);
        String full = check(source, false);
        String compact = check(source, true);
        assertEquals(original, GSON.toJson(source));
        for (int round = -WARMUP_ROUNDS; round < SAMPLE_ROUNDS; round++) {
            boolean compactFirst = round % 2 == 0;
            for (boolean projected : List.of(compactFirst, !compactFirst)) {
                String metrics = measure(source, projected);
                if (round >= 0) {
                    rows.add(source.getUpstreamDataList().size() + "," + props + "," + round + ","
                            + (projected ? "compact," + compact : "full," + full) + "," + metrics);
                }
            }
        }
    }

    private String check(final DiscoverySyncData source, final boolean compact) throws IOException {
        String json = encode(source, compact);
        WebsocketData<?> envelope = GSON.fromJson(json, WebsocketData.class);
        assertEquals(GROUP, envelope.getGroupType());
        assertEquals(EVENT, envelope.getEventType());
        List<DiscoverySyncData> decoded = decode(json);
        assertEquals(1, decoded.size());
        DiscoverySyncData actual = decoded.get(0);
        assertEquals(compact ? null : source.getDiscoveryHandlerId(), actual.getDiscoveryHandlerId());
        assertEquals(source.getSelectorId(), actual.getSelectorId());
        assertEquals(source.getSelectorName(), actual.getSelectorName());
        assertEquals(source.getNamespaceId(), actual.getNamespaceId());
        assertEquals(source.getPluginName(), actual.getPluginName());
        assertEquals(source.getUpstreamDataList().size(), actual.getUpstreamDataList().size());
        for (int i = 0; i < source.getUpstreamDataList().size(); i++) {
            DiscoveryUpstreamData expected = source.getUpstreamDataList().get(i);
            DiscoveryUpstreamData upstream = actual.getUpstreamDataList().get(i);
            assertEquals(expected.getUrl(), upstream.getUrl());
            assertEquals(expected.getProtocol(), upstream.getProtocol());
            assertEquals(expected.getDateCreated(), upstream.getDateCreated());
            assertEquals(expected.getStatus(), upstream.getStatus());
            assertEquals(expected.getWeight(), upstream.getWeight());
            assertEquals(expected.getProps(), upstream.getProps());
            assertEquals(compact ? null : expected.getId(), upstream.getId());
            assertEquals(compact ? null : expected.getDateUpdated(), upstream.getDateUpdated());
            assertEquals(compact ? null : expected.getDiscoveryHandlerId(), upstream.getDiscoveryHandlerId());
            assertEquals(compact ? null : expected.getNamespaceId(), upstream.getNamespaceId());
        }
        byte[] bytes = json.getBytes(StandardCharsets.UTF_8);
        ByteArrayOutputStream buffer = new ByteArrayOutputStream();
        try (GZIPOutputStream gzip = new GZIPOutputStream(buffer)) {
            gzip.write(bytes);
        }
        return bytes.length + "," + buffer.size();
    }

    private String measure(final DiscoverySyncData source, final boolean compact) {
        long gcBefore = collections();
        long allocated = THREAD.getCurrentThreadAllocatedBytes();
        long cpu = THREAD.getCurrentThreadCpuTime();
        long start = System.nanoTime();
        String json = encode(source, compact);
        long encoded = System.nanoTime();
        long encodedCpu = THREAD.getCurrentThreadCpuTime();
        long encodedBytes = THREAD.getCurrentThreadAllocatedBytes();
        long decodeStart = System.nanoTime();
        List<DiscoverySyncData> decoded = decode(json);
        long end = System.nanoTime();
        long totalCpu = THREAD.getCurrentThreadCpuTime();
        long totalBytes = THREAD.getCurrentThreadAllocatedBytes();
        long gc = collections() - gcBefore;
        assertEquals(source.getUpstreamDataList().size(), decoded.get(0).getUpstreamDataList().size());
        return (encoded - start) + "," + (encodedCpu - cpu) + "," + (encodedBytes - allocated) + ","
                + (end - decodeStart) + "," + (totalCpu - encodedCpu) + "," + (totalBytes - encodedBytes) + "," + gc;
    }

    private long collections() {
        return COLLECTORS.stream().mapToLong(GarbageCollectorMXBean::getCollectionCount).sum();
    }

    private String encode(final DiscoverySyncData source, final boolean compact) {
        Object payload = compact ? DiscoverySyncPayload.from(source) : source;
        return GSON.toJson(new WebsocketData<>(GROUP, EVENT, List.of(payload)));
    }

    private List<DiscoverySyncData> decode(final String json) {
        // Mirror ShenyuWebsocketClient.applyConfig and DiscoveryUpstreamDataHandler.convert.
        WebsocketData<?> envelope = GSON.fromJson(json, WebsocketData.class);
        return GSON.fromList(GSON.toJson(envelope.getData()), DiscoverySyncData.class);
    }

    private DiscoverySyncData snapshot(final int count, final int metadataBytes) {
        DiscoverySyncData data = new DiscoverySyncData();
        data.setSelectorId("1000000000000000001");
        data.setSelectorName("/orders/**");
        data.setPluginName("divide");
        data.setNamespaceId("ns-orders");
        data.setDiscoveryHandlerId("1000000000000000002");
        List<DiscoveryUpstreamData> upstreams = new ArrayList<>(count);
        LocalDateTime start = LocalDateTime.of(2026, 1, 1, 0, 0);
        Random random = new Random(7832);
        byte[] metadata = new byte[metadataBytes];
        for (int i = 0; i < count; i++) {
            random.nextBytes(metadata);
            String padding = Base64.getEncoder().encodeToString(metadata);
            upstreams.add(DiscoveryUpstreamData.builder()
                    .id(Long.toString(2000000000000000000L + i)).discoveryHandlerId(data.getDiscoveryHandlerId())
                    .namespaceId(data.getNamespaceId()).dateCreated(Timestamp.valueOf(start.plusSeconds(i)))
                    .dateUpdated(Timestamp.valueOf(start.plusSeconds(i + 60))).protocol("http://")
                    .url("10.0." + (i / 250) + "." + (1 + i % 250) + ":8080").status(i % 2).weight(1 + i % 100)
                    .props("{\"zone\":\"az-" + (i % 3) + "\",\"instance\":\"" + i + "\",\"metadata\":\"" + padding + "\"}")
                    .build());
        }
        data.setUpstreamDataList(upstreams);
        return data;
    }
}
