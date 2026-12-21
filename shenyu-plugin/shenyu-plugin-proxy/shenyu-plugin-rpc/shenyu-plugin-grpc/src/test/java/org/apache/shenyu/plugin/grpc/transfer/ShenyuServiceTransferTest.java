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

package org.apache.shenyu.plugin.grpc.transfer;

import org.apache.shenyu.plugin.grpc.resolver.ShenyuServiceInstance;
import org.junit.jupiter.api.Test;

import java.util.HashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link ShenyuServiceTransfer}.
 */
public final class ShenyuServiceTransferTest {

    @Test
    public void testDeepCopyHandlesNullAndReturnsNewInstanceSharingMetadata() {
        assertNull(ShenyuServiceTransfer.INSTANCE.deepCopy(null));

        Map<String, String> metadata = new HashMap<>();
        metadata.put("weight", "60");
        metadata.put("status", "true");
        ShenyuServiceInstance source = new ShenyuServiceInstance("127.0.0.1", 8080, metadata);

        ShenyuServiceInstance copied = ShenyuServiceTransfer.INSTANCE.deepCopy(source);

        assertNotSame(source, copied);
        assertEquals("127.0.0.1", copied.getHost());
        assertEquals(8080, copied.getPort());
        // deepCopy builds a new instance but passes the metadata map through, so later writes stay visible through the copy.
        assertSame(metadata, copied.getMetadata());
        metadata.put("status", "false");
        assertEquals("false", copied.getMetadata().get("status"));
    }
}
