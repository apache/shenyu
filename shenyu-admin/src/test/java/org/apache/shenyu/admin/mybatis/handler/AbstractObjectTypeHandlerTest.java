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

import org.junit.jupiter.api.Test;

import java.sql.CallableStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link AbstractObjectTypeHandler}.
 */
public class AbstractObjectTypeHandlerTest {

    private static final String LEVELS_COLUMN = "levels";

    private static final String LABELS_COLUMN = "labels";

    private static final int COLUMN_INDEX = 1;

    private static final String LEVELS_JSON = "[0,1]";

    private static final String LABELS_JSON = "{\"env\":\"prod\"}";

    private static final String LABEL_KEY = "env";

    private static final String LABEL_VALUE = "prod";

    @Test
    public void testListByteTypeHandlerGetNullableResult() throws SQLException {
        final ListByteTypeHandler handler = new ListByteTypeHandler();
        final ResultSet resultSet = mock(ResultSet.class);
        when(resultSet.getString(LEVELS_COLUMN)).thenReturn(LEVELS_JSON);
        when(resultSet.getString(COLUMN_INDEX)).thenReturn(LEVELS_JSON);
        final CallableStatement callableStatement = mock(CallableStatement.class);
        when(callableStatement.getString(COLUMN_INDEX)).thenReturn(LEVELS_JSON);

        assertListByteResult(handler.getNullableResult(resultSet, LEVELS_COLUMN));
        assertListByteResult(handler.getNullableResult(resultSet, COLUMN_INDEX));
        assertListByteResult(handler.getNullableResult(callableStatement, COLUMN_INDEX));
    }

    @Test
    public void testMapStringTypeHandlerGetNullableResult() throws SQLException {
        final MapStringTypeHandler handler = new MapStringTypeHandler();
        final ResultSet resultSet = mock(ResultSet.class);
        when(resultSet.getString(LABELS_COLUMN)).thenReturn(LABELS_JSON);
        when(resultSet.getString(COLUMN_INDEX)).thenReturn(LABELS_JSON);
        final CallableStatement callableStatement = mock(CallableStatement.class);
        when(callableStatement.getString(COLUMN_INDEX)).thenReturn(LABELS_JSON);

        final Map<String, String> expected = Collections.singletonMap(LABEL_KEY, LABEL_VALUE);
        assertEquals(expected, handler.getNullableResult(resultSet, LABELS_COLUMN));
        assertEquals(expected, handler.getNullableResult(resultSet, COLUMN_INDEX));
        assertEquals(expected, handler.getNullableResult(callableStatement, COLUMN_INDEX));
    }

    @Test
    public void testEmptyAndNullReturnNull() throws SQLException {
        final ListByteTypeHandler listHandler = new ListByteTypeHandler();
        final MapStringTypeHandler mapHandler = new MapStringTypeHandler();
        final ResultSet emptyResultSet = mock(ResultSet.class);
        when(emptyResultSet.getString(LEVELS_COLUMN)).thenReturn("");
        when(emptyResultSet.getString(COLUMN_INDEX)).thenReturn("");
        final CallableStatement emptyCallableStatement = mock(CallableStatement.class);
        when(emptyCallableStatement.getString(COLUMN_INDEX)).thenReturn("");

        assertNull(listHandler.getNullableResult(emptyResultSet, LEVELS_COLUMN));
        assertNull(listHandler.getNullableResult(emptyResultSet, COLUMN_INDEX));
        assertNull(listHandler.getNullableResult(emptyCallableStatement, COLUMN_INDEX));
        assertNull(mapHandler.getNullableResult(emptyResultSet, LEVELS_COLUMN));
        assertNull(mapHandler.getNullableResult(emptyResultSet, COLUMN_INDEX));
        assertNull(mapHandler.getNullableResult(emptyCallableStatement, COLUMN_INDEX));

        final ResultSet nullResultSet = mock(ResultSet.class);
        when(nullResultSet.getString(LEVELS_COLUMN)).thenReturn(null);
        when(nullResultSet.getString(COLUMN_INDEX)).thenReturn(null);
        final CallableStatement nullCallableStatement = mock(CallableStatement.class);
        when(nullCallableStatement.getString(COLUMN_INDEX)).thenReturn(null);

        assertNull(listHandler.getNullableResult(nullResultSet, LEVELS_COLUMN));
        assertNull(listHandler.getNullableResult(nullResultSet, COLUMN_INDEX));
        assertNull(listHandler.getNullableResult(nullCallableStatement, COLUMN_INDEX));
        assertNull(mapHandler.getNullableResult(nullResultSet, LEVELS_COLUMN));
        assertNull(mapHandler.getNullableResult(nullResultSet, COLUMN_INDEX));
        assertNull(mapHandler.getNullableResult(nullCallableStatement, COLUMN_INDEX));
    }

    private void assertListByteResult(final List<Byte> result) {
        assertEquals(Arrays.asList((byte) 0, (byte) 1), result);
        assertTrue(((List<?>) result).get(0) instanceof Byte);
    }
}
