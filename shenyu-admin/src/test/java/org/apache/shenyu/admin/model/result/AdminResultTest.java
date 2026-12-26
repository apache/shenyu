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

package org.apache.shenyu.admin.model.result;

import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

class AdminResultTest {

    @Test
    void comparesCodeMessageAndPayloadByValue() {
        AdminResult<List<String>> result = new AdminResult<>(200, "ok", List.of("orders"));
        AdminResult<List<String>> copy = new AdminResult<>(200, "ok", List.of("orders"));
        assertEquals(result, copy);
        assertEquals(result.hashCode(), copy.hashCode());
        assertNotEquals(result, new AdminResult<>(400, "ok", List.of("orders")));
        assertNotEquals(result, new AdminResult<>(200, "failed", List.of("orders")));
        assertNotEquals(result, new AdminResult<>(200, "ok", null));
    }
}
