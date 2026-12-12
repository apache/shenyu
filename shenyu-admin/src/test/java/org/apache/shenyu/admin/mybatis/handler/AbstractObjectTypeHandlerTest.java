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

import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import java.sql.CallableStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Arrays;
import java.util.Collections;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link AbstractObjectTypeHandler}.
 */
public class AbstractObjectTypeHandlerTest {

    private static final String LEVELS_COLUMN = "levels";

    private static final String LABELS_COLUMN = "labels";

    private static final int COLUMN_INDEX = 1;

    @ParameterizedTest
    @MethodSource("storedColumns")
    public void testGetNullableResult(final AbstractObjectTypeHandler<?> handler, final String column,
                                      final String json, final Object expected) throws SQLException {
        final ResultSet resultSet = mock(ResultSet.class);
        when(resultSet.getString(column)).thenReturn(json);
        when(resultSet.getString(COLUMN_INDEX)).thenReturn(json);
        final CallableStatement callableStatement = mock(CallableStatement.class);
        when(callableStatement.getString(COLUMN_INDEX)).thenReturn(json);

        // equals compares the element types too, so levels read back as Double would not match
        assertEquals(expected, handler.getNullableResult(resultSet, column));
        assertEquals(expected, handler.getNullableResult(resultSet, COLUMN_INDEX));
        assertEquals(expected, handler.getNullableResult(callableStatement, COLUMN_INDEX));
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = " ")
    public void testBlankValueReturnsNull(final String data) throws SQLException {
        final ResultSet resultSet = mock(ResultSet.class);
        when(resultSet.getString(LEVELS_COLUMN)).thenReturn(data);
        when(resultSet.getString(LABELS_COLUMN)).thenReturn(data);
        when(resultSet.getString(COLUMN_INDEX)).thenReturn(data);
        final CallableStatement callableStatement = mock(CallableStatement.class);
        when(callableStatement.getString(COLUMN_INDEX)).thenReturn(data);

        assertNullResult(new ListByteTypeHandler(), LEVELS_COLUMN, resultSet, callableStatement);
        assertNullResult(new MapStringTypeHandler(), LABELS_COLUMN, resultSet, callableStatement);
    }

    private static Stream<Arguments> storedColumns() {
        return Stream.of(
                Arguments.of(new ListByteTypeHandler(), LEVELS_COLUMN, "[0,1]", Arrays.asList((byte) 0, (byte) 1)),
                Arguments.of(new MapStringTypeHandler(), LABELS_COLUMN, "{\"env\":\"prod\"}", Collections.singletonMap("env", "prod")));
    }

    private static void assertNullResult(final AbstractObjectTypeHandler<?> handler, final String column,
                                         final ResultSet resultSet, final CallableStatement callableStatement) throws SQLException {
        assertNull(handler.getNullableResult(resultSet, column));
        assertNull(handler.getNullableResult(resultSet, COLUMN_INDEX));
        assertNull(handler.getNullableResult(callableStatement, COLUMN_INDEX));
    }
}
