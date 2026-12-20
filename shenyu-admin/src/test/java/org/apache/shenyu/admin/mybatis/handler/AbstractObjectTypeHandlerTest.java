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

package org.apache.shenyu.admin.mybatis.handler;

import org.apache.ibatis.type.JdbcType;
import org.junit.jupiter.api.Test;

import java.sql.CallableStatement;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link AbstractObjectTypeHandler}, {@link MapStringTypeHandler}, and {@link ListByteTypeHandler}.
 */
public final class AbstractObjectTypeHandlerTest {

    @Test
    public void testMapStringTypeHandlerRoundTripAndBlankResults() throws SQLException {
        MapStringTypeHandler handler = new MapStringTypeHandler();
        PreparedStatement ps = mock(PreparedStatement.class);
        handler.setNonNullParameter(ps, 1, Collections.singletonMap("k", "v"), JdbcType.VARCHAR);
        verify(ps).setString(1, "{\"k\":\"v\"}");

        ResultSet rs = mock(ResultSet.class);
        when(rs.getString("props")).thenReturn("{\"env\":\"prod\"}");
        when(rs.getString(2)).thenReturn("   ");
        Map<String, String> byName = handler.getNullableResult(rs, "props");
        assertEquals(Collections.singletonMap("env", "prod"), byName);
        assertNull(handler.getNullableResult(rs, 2));

        CallableStatement cs = mock(CallableStatement.class);
        when(cs.getString(1)).thenReturn("{\"a\":\"1\"}");
        assertEquals(Collections.singletonMap("a", "1"), handler.getNullableResult(cs, 1));
    }

    @Test
    public void testListByteTypeHandlerRoundTripAndNullResults() throws SQLException {
        ListByteTypeHandler handler = new ListByteTypeHandler();
        PreparedStatement ps = mock(PreparedStatement.class);
        handler.setNonNullParameter(ps, 1, Arrays.asList((byte) 1, (byte) 2), JdbcType.VARCHAR);
        verify(ps).setString(1, "[1,2]");

        ResultSet rs = mock(ResultSet.class);
        when(rs.getString("levels")).thenReturn(null);
        when(rs.getString(1)).thenReturn("[1,2]");
        assertNull(handler.getNullableResult(rs, "levels"));
        List<Byte> parsed = handler.getNullableResult(rs, 1);
        assertEquals(Arrays.asList((byte) 1, (byte) 2), parsed);

        CallableStatement cs = mock(CallableStatement.class);
        when(cs.getString(3)).thenReturn("");
        assertNull(handler.getNullableResult(cs, 3));
        when(cs.getString(4)).thenReturn("[3,4]");
        assertEquals(Arrays.asList((byte) 3, (byte) 4), handler.getNullableResult(cs, 4));
    }
}
