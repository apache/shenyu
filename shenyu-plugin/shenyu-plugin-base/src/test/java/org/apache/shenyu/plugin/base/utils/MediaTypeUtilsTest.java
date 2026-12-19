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

package org.apache.shenyu.plugin.base.utils;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.MediaType;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests media types forwarded as bytes by the HTTP and logging plugins.
 */
class MediaTypeUtilsTest {

    @ParameterizedTest
    @ValueSource(strings = {
        "text/event-stream;charset=UTF-8",
        "multipart/mixed;boundary=parts",
        "image/png",
        "image/jpeg",
        "image/gif",
        "application/x-ndjson",
        "application/pdf",
        "application/octet-stream",
        "multipart/form-data;boundary=parts"
    })
    void testTreatsStreamingBinaryAndMultipartTypesAsByteTypes(final String contentType) {
        assertTrue(MediaTypeUtils.isByteType(MediaType.parseMediaType(contentType)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"text/plain;charset=UTF-8", "application/json", "application/xml"})
    void testOrdinaryTextAndJsonAreNotByteTypes(final String contentType) {
        assertFalse(MediaTypeUtils.isByteType(MediaType.parseMediaType(contentType)));
    }

    @Test
    void testUnknownContentTypeIsNotAByteType() {
        assertFalse(MediaTypeUtils.isByteType(null));
    }
}
