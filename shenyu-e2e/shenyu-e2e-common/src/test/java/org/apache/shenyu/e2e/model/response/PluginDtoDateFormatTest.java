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

package org.apache.shenyu.e2e.model.response;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;

import java.time.Instant;
import java.util.Date;
import java.util.Locale;
import java.util.TimeZone;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Regression tests for calendar-year date formatting in {@link PluginDTO} and {@link NamespacePluginDTO}.
 */
public class PluginDtoDateFormatTest {

    private static final String CREATED_TEXT = "2025-12-31 12:34:56";

    private static final String UPDATED_TEXT = "2026-12-31 23:59:59";

    private static final Date CREATED_DATE = Date.from(Instant.parse("2025-12-31T12:34:56Z"));

    private static final Date UPDATED_DATE = Date.from(Instant.parse("2026-12-31T23:59:59Z"));

    @Test
    void testPluginDtoUsesCalendarYearForWeekYearBoundaryDates() throws Exception {
        ObjectMapper mapper = createUtcMapper();

        PluginDTO dto = new PluginDTO();
        dto.setDateCreated(CREATED_DATE);
        dto.setDateUpdated(UPDATED_DATE);

        JsonNode tree = mapper.readTree(mapper.writeValueAsString(dto));
        assertEquals(CREATED_TEXT, tree.get("dateCreated").asText());
        assertEquals(UPDATED_TEXT, tree.get("dateUpdated").asText());

        String json = "{\"dateCreated\":\"" + CREATED_TEXT + "\",\"dateUpdated\":\"" + UPDATED_TEXT + "\"}";
        PluginDTO deserialized = mapper.readValue(json, PluginDTO.class);
        assertEquals(CREATED_DATE, deserialized.getDateCreated());
        assertEquals(UPDATED_DATE, deserialized.getDateUpdated());
    }

    @Test
    void testNamespacePluginDtoUsesCalendarYearForWeekYearBoundaryDates() throws Exception {
        ObjectMapper mapper = createUtcMapper();

        NamespacePluginDTO dto = new NamespacePluginDTO();
        dto.setDateCreated(CREATED_DATE);
        dto.setDateUpdated(UPDATED_DATE);

        JsonNode tree = mapper.readTree(mapper.writeValueAsString(dto));
        assertEquals(CREATED_TEXT, tree.get("dateCreated").asText());
        assertEquals(UPDATED_TEXT, tree.get("dateUpdated").asText());

        String json = "{\"dateCreated\":\"" + CREATED_TEXT + "\",\"dateUpdated\":\"" + UPDATED_TEXT + "\"}";
        NamespacePluginDTO deserialized = mapper.readValue(json, NamespacePluginDTO.class);
        assertEquals(CREATED_DATE, deserialized.getDateCreated());
        assertEquals(UPDATED_DATE, deserialized.getDateUpdated());
    }

    private ObjectMapper createUtcMapper() {
        ObjectMapper mapper = new ObjectMapper();
        mapper.setLocale(Locale.US);
        mapper.setTimeZone(TimeZone.getTimeZone("UTC"));
        return mapper;
    }
}
