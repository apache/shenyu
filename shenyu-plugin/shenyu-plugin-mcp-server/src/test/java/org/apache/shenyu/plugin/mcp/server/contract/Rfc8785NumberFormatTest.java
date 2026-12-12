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

package org.apache.shenyu.plugin.mcp.server.contract;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The number writer of {@link Rfc8785TestCanonicalizer} against ECMA-262 Number::toString (RFC 8785 section 3.2.2.3).
 *
 * <p>The expected texts come from JSON.stringify in Node.js (src/test/resources/mcp/number-format/provenance.json), not from the
 * writer under test. The powers of two and their neighbours are where the round-trip interval of a double is asymmetric.</p>
 */
class Rfc8785NumberFormatTest {

    private static final Path TABLE = Paths.get("src/test/resources/mcp/number-format/two-powers.json");

    private static final int TABLE_ROWS = 6290;

    private static final int HEX = 16;

    private static final int SHOWN = 10;

    @Test
    void testTheBitPattern0x0060000000000000IsWrittenAsItsShortestRoundTrip() {
        assertEquals("7.120236347223045e-307", Rfc8785TestCanonicalizer.formatNumber(Double.longBitsToDouble(0x0060000000000000L)));
    }

    @Test
    void testThePowersOfTwoAndTheirNeighboursMatchJsonStringify() throws IOException {
        final JsonNode rows = new ObjectMapper().readTree(Files.readAllBytes(TABLE)).get("rows");
        assertEquals(TABLE_ROWS, rows.size());
        final List<String> differences = new ArrayList<>();
        for (final JsonNode row : rows) {
            final double value = Double.longBitsToDouble(Long.parseUnsignedLong(row.get(0).asText(), HEX));
            final String written = Rfc8785TestCanonicalizer.formatNumber(value);
            if (!written.equals(row.get(1).asText())) {
                differences.add(row.get(0).asText() + ": " + written + " instead of " + row.get(1).asText());
            }
        }
        assertTrue(differences.isEmpty(), differences.size() + " differences, first: " + differences.subList(0, Math.min(SHOWN, differences.size())));
    }

    @Test
    void testTheSignOfANegativeValueAndNegativeZero() {
        assertEquals("-7.120236347223045e-307", Rfc8785TestCanonicalizer.formatNumber(-Double.longBitsToDouble(0x0060000000000000L)));
        assertEquals("0", Rfc8785TestCanonicalizer.formatNumber(-0.0));
    }
}
