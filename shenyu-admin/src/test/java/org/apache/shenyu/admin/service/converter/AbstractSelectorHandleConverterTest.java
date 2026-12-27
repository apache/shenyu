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

package org.apache.shenyu.admin.service.converter;

import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.common.dto.convert.selector.CommonUpstream;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mockStatic;

class AbstractSelectorHandleConverterTest {

    private final AbstractSelectorHandleConverter converter = new DivideSelectorHandleConverter();

    @Test
    void removesOnlyExpiredOfflineUpstreamsAndRevivesMatchingUrls() {
        long now = System.currentTimeMillis();
        CommonUpstream expired = new CommonUpstream("http://", "orders", "localhost:8080", false, 0L);
        CommonUpstream recent = new CommonUpstream("http://", "orders", "localhost:8081", false, now);
        CommonUpstream recovered = new CommonUpstream("http://", "orders", "localhost:8082", false, 0L);
        CommonUpstream alive = new CommonUpstream("http://", "new-host", "localhost:8082", true, now);

        try (MockedStatic<UpstreamCheckService> service = mockStatic(UpstreamCheckService.class)) {
            service.when(UpstreamCheckService::getZombieRemovalTimes).thenReturn(300);
            List<CommonUpstream> result = converter.updateStatusAndFilter(List.of(expired, recent, recovered), List.of(alive));
            assertEquals(List.of(recent, recovered), result);
            assertFalse(recent.isStatus());
            assertTrue(recovered.isStatus());
            assertTrue(recovered.getTimestamp() >= now);
        }
    }
}
