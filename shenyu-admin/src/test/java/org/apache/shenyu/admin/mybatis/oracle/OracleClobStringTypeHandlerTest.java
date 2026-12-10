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

import org.apache.ibatis.type.JdbcType;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.io.IOException;
import java.io.Reader;
import java.sql.CallableStatement;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link OracleClobStringTypeHandler}.
 */
public final class OracleClobStringTypeHandlerTest {

    @Test
    public void testSetNonNullParameterBindsClobReader() throws SQLException, IOException {
        OracleClobStringTypeHandler handler = new OracleClobStringTypeHandler();
        PreparedStatement ps = mock(PreparedStatement.class);

        handler.setNonNullParameter(ps, 2, "large-payload", JdbcType.CLOB);

        ArgumentCaptor<Reader> readerCaptor = ArgumentCaptor.forClass(Reader.class);
        verify(ps).setClob(eq(2), readerCaptor.capture());
        char[] buf = new char[13];
        int read = readerCaptor.getValue().read(buf);
        assertEquals(13, read);
        assertEquals("large-payload", new String(buf));
    }

    @Test
    public void testGetNullableResultDelegatesToStringGetters() throws SQLException {
        ResultSet rs = mock(ResultSet.class);
        when(rs.getString("handle")).thenReturn("h1");
        when(rs.getString("empty")).thenReturn(null);
        when(rs.getString(1)).thenReturn("h2");
        final OracleClobStringTypeHandler handler = new OracleClobStringTypeHandler();
        assertEquals("h1", handler.getNullableResult(rs, "handle"));
        assertNull(handler.getNullableResult(rs, "empty"));
        assertEquals("h2", handler.getNullableResult(rs, 1));
        verify(rs).getString("handle");
        verify(rs).getString("empty");
        verify(rs).getString(1);

        CallableStatement cs = mock(CallableStatement.class);
        when(cs.getString(3)).thenReturn("h3");
        assertEquals("h3", handler.getNullableResult(cs, 3));
        verify(cs).getString(3);
    }
}
