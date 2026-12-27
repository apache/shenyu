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

package org.apache.shenyu.admin.mapper;

import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.model.entity.AlertReceiverDO;
import org.apache.shenyu.alert.model.AlertReceiverDTO;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Resource;
import java.sql.Timestamp;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test cases for AlertReceiverMapper.
 */
public final class AlertReceiverMapperTest extends AbstractSpringIntegrationTest {

    private static final List<Byte> LEVELS = Arrays.asList((byte) 0, (byte) 1);

    private static final Map<String, String> LABELS = Collections.singletonMap("service", "order");

    @Resource
    private AlertReceiverMapper alertReceiverMapper;

    @Test
    public void testUpdateAccessTokenSelective() {
        AlertReceiverDO receiver = newReceiver();
        receiver.setAccessToken("original-token");

        try {
            assertEquals(1, alertReceiverMapper.insert(receiver));

            AlertReceiverDO update = new AlertReceiverDO();
            update.setId(receiver.getId());
            update.setAccessToken("dingtalk-token-abc123");
            assertEquals(1, alertReceiverMapper.updateByPrimaryKeySelective(update));

            AlertReceiverDO updated = alertReceiverMapper.selectByPrimaryKey(receiver.getId());
            assertEquals("dingtalk-token-abc123", updated.getAccessToken());
            assertEquals("DingTalk receiver", updated.getName());
        } finally {
            alertReceiverMapper.deleteByIds(Collections.singletonList(receiver.getId()));
        }
    }

    @Test
    public void testDispatchQueriesReadLevelsAndLabels() {
        AlertReceiverDO receiver = newReceiver();
        receiver.setLevels(LEVELS);
        receiver.setLabels(LABELS);

        try {
            assertEquals(1, alertReceiverMapper.insert(receiver));

            assertStoredFilters(receiver.getId(), alertReceiverMapper.selectByNamespaceId(SYS_DEFAULT_NAMESPACE_ID));
            assertStoredFilters(receiver.getId(), alertReceiverMapper.selectAll());
        } finally {
            alertReceiverMapper.deleteByIds(Collections.singletonList(receiver.getId()));
        }
    }

    private static AlertReceiverDO newReceiver() {
        AlertReceiverDO receiver = new AlertReceiverDO();
        receiver.setId(UUIDUtils.getInstance().generateShortUuid());
        receiver.setName("DingTalk receiver");
        receiver.setEnable(true);
        receiver.setType((byte) 5);
        receiver.setMatchAll(false);
        receiver.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
        Timestamp now = new Timestamp(System.currentTimeMillis());
        receiver.setDateCreated(now);
        receiver.setDateUpdated(now);
        return receiver;
    }

    private static void assertStoredFilters(final String id, final List<AlertReceiverDTO> receivers) {
        AlertReceiverDTO stored = receivers.stream().filter(receiver -> id.equals(receiver.getId())).findFirst().orElseThrow();
        // List.equals compares Byte elements, so values read back as Double would not match
        assertEquals(LEVELS, stored.getLevels());
        assertEquals(LABELS, stored.getLabels());
    }
}
