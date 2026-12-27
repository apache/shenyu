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

package org.apache.shenyu.admin.mybatis.oracle;

import org.apache.ibatis.executor.Executor;
import org.apache.ibatis.mapping.MappedStatement;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.junit.jupiter.api.Test;

import java.sql.SQLException;
import java.sql.Timestamp;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class OracleSQLUpdateInterceptorTest {

    private final Executor executor = mock(Executor.class);

    private final Executor intercepted = (Executor) new OracleSQLUpdateInterceptor().plugin(executor);

    private final MappedStatement statement = mock(MappedStatement.class);

    @Test
    void fillsInheritedUpdateTimeBeforeDelegating() throws SQLException {
        PluginDO plugin = new PluginDO();
        when(executor.update(statement, plugin)).thenAnswer(invocation -> {
            assertNotNull(plugin.getDateUpdated());
            assertNull(plugin.getDateCreated());
            return 2;
        });

        assertEquals(2, intercepted.update(statement, plugin));
        verify(executor).update(statement, plugin);
    }

    @Test
    void preservesExplicitUpdateTime() throws SQLException {
        PluginDO plugin = new PluginDO();
        Timestamp timestamp = Timestamp.valueOf("2024-01-01 12:00:00");
        plugin.setDateUpdated(timestamp);
        intercepted.update(statement, plugin);
        assertEquals(timestamp, plugin.getDateUpdated());
    }
}
