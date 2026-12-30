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

package org.apache.shenyu.admin.model.dto;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializationFeature;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

import java.sql.Timestamp;
import java.time.Instant;
import java.util.List;
import java.util.TimeZone;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

class DiscoverySyncPayloadTest {

    @ParameterizedTest
    @CsvSource({"UTC, 2026-12-03 00:00:00", "GMT+08:00, 2026-12-03 08:00:00"})
    void jacksonCreationTimeCanBeReadByTheGateway(final String adminTimeZone, final String expectedLocalTime) throws JsonProcessingException {
        ObjectMapper mapper = new ObjectMapper().disable(SerializationFeature.WRITE_DATES_AS_TIMESTAMPS)
                .setTimeZone(TimeZone.getTimeZone(adminTimeZone));
        DiscoverySyncData source = new DiscoverySyncData();
        DiscoveryUpstreamData upstream = new DiscoveryUpstreamData();
        upstream.setDateCreated(Timestamp.from(Instant.parse("2026-12-03T00:00:00.456Z")));
        source.setUpstreamDataList(List.of(upstream, new DiscoveryUpstreamData()));

        DiscoverySyncData full = GsonUtils.getGson().fromJson(mapper.writeValueAsString(source), DiscoverySyncData.class);
        String compactJson = mapper.writeValueAsString(DiscoverySyncPayload.from(source));
        DiscoverySyncData compact = GsonUtils.getGson().fromJson(compactJson, DiscoverySyncData.class);

        Timestamp legacyTime = full.getUpstreamDataList().get(0).getDateCreated();
        assertEquals(Timestamp.valueOf(expectedLocalTime), legacyTime);
        assertEquals(legacyTime, compact.getUpstreamDataList().get(0).getDateCreated());
        assertNull(compact.getUpstreamDataList().get(1).getDateCreated());
    }
}
