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

package org.apache.shenyu.k8s.reconciler;

import org.junit.jupiter.api.Test;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test case for {@link IngressTlsStreams}.
 */
class IngressTlsStreamsTest {

    @Test
    void shouldReadAReusedStreamForEveryHost() throws IOException {
        byte[] certificate = "certificate".getBytes(StandardCharsets.US_ASCII);
        ByteArrayInputStream shared = new ByteArrayInputStream(certificate);

        byte[] first = IngressTlsStreams.read(shared);
        byte[] second = IngressTlsStreams.read(shared);

        assertEquals("certificate", new String(first, StandardCharsets.US_ASCII));
        assertArrayEquals(first, second);
    }
}
