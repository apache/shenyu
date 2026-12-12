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

package org.apache.shenyu.plugin.shadow.compare;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.List;
import java.util.Optional;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * test case for {@link JsonPaths}.
 */
public final class JsonPathsTest {

    private static final String SOURCE = "{\"meta\":{\"traceId\":\"1\",\"spanId\":\"2\"},\"body\":\"kept\"}";

    @Test
    public void testNormalizedIsAnIndependentCopyWhichLeavesTheSourceUntouched() {
        JsonObject source = parse(SOURCE).getAsJsonObject();

        JsonElement normalized = JsonPaths.normalized(source, List.of("$.meta.traceId"));

        assertNotSame(source, normalized);
        assertNotSame(source.get("meta"), normalized.getAsJsonObject().get("meta"));
        assertEquals(parse("{\"meta\":{\"spanId\":\"2\"},\"body\":\"kept\"}"), normalized);
        assertEquals(parse(SOURCE), source);
        // a change of either tree stays in that tree
        normalized.getAsJsonObject().get("meta").getAsJsonObject().addProperty("changedCopy", true);
        source.getAsJsonObject().get("meta").getAsJsonObject().addProperty("changedSource", true);
        assertFalse(source.getAsJsonObject().get("meta").getAsJsonObject().has("changedCopy"));
        assertFalse(normalized.getAsJsonObject().get("meta").getAsJsonObject().has("changedSource"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"$.meta.traceId", "meta.traceId", ".meta.traceId", " $.meta.traceId "})
    public void testEveryPathNotationRemovesTheSameMember(final String path) {
        assertEquals(parse("{\"meta\":{\"spanId\":\"2\"},\"body\":\"kept\"}"), JsonPaths.normalized(parse(SOURCE), List.of(path)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"", " ", "$", "$.", "."})
    public void testABlankPathRemovesNothing(final String path) {
        JsonElement source = parse(SOURCE);

        assertEquals(source, JsonPaths.normalized(source, List.of(path)));
    }

    @ParameterizedTest
    @MethodSource("membersInsideArrays")
    public void testAnIgnoredMemberIsRemovedFromEveryObjectOfAnArray(final String path, final String json, final String expected) {
        assertEquals(parse(expected), JsonPaths.normalized(parse(json), List.of(path)));
    }

    @ParameterizedTest
    @MethodSource("pathsWithoutAMatch")
    public void testAPathWithoutAMatchLeavesTheBodyUntouched(final String path, final String json) {
        JsonElement source = parse(json);

        assertEquals(source, JsonPaths.normalized(source, List.of(path)));
    }

    @Test
    public void testEveryIgnoredPathIsRemoved() {
        JsonElement source = parse("{\"a\":1,\"b\":{\"c\":3,\"d\":4},\"e\":5}");

        assertEquals(parse("{\"b\":{\"d\":4}}"), JsonPaths.normalized(source, List.of("$.a", "b.c", "$.e")));
    }

    @ParameterizedTest
    @MethodSource("equalBodies")
    public void testEqualBodiesHaveNoDifference(final String left, final String right) {
        assertTrue(JsonPaths.firstDifference(parse(left), parse(right), "$").isEmpty());
    }

    @ParameterizedTest
    @MethodSource("differences")
    public void testTheFirstDifferenceNamesThePathOfTheMemberWhichDiffers(final String left, final String right, final String path) {
        assertEquals(Optional.of(path), JsonPaths.firstDifference(parse(left), parse(right), "$"));
    }

    @Test
    public void testTheReportedPathStartsWithTheGivenPath() {
        String left = "{\"a\":[{\"b\":1},{\"b\":1}]}";
        String right = "{\"a\":[{\"b\":1},{\"b\":2}]}";

        assertEquals(Optional.of("response.a[1].b"), JsonPaths.firstDifference(parse(left), parse(right), "response"));
    }

    static Stream<Arguments> membersInsideArrays() {
        return Stream.of(
                Arguments.of("$.items.id", "{\"items\":[{\"id\":1,\"name\":\"a\"},{\"id\":2,\"name\":\"b\"}]}",
                        "{\"items\":[{\"name\":\"a\"},{\"name\":\"b\"}]}"),
                Arguments.of("id", "[{\"id\":1},{\"id\":2}]", "[{},{}]"),
                Arguments.of("$.id", "[[{\"id\":1}],[{\"id\":1},{\"id\":2}]]", "[[{}],[{},{}]]"));
    }

    static Stream<Arguments> pathsWithoutAMatch() {
        return Stream.of(
                Arguments.of("$.missing", SOURCE),
                Arguments.of("$.meta.missing", SOURCE),
                // the member on the way is a primitive, which has no members below it
                Arguments.of("$.meta.traceId.deeper", SOURCE),
                Arguments.of("$.meta.deeper", "{\"meta\":\"text\"}"),
                // the body itself is neither an object nor an array
                Arguments.of("$.meta", "\"text\""),
                Arguments.of("$.meta", "[1,\"text\"]"),
                Arguments.of("$.meta", "null"));
    }

    static Stream<Arguments> equalBodies() {
        return Stream.of(
                Arguments.of("{\"a\":1,\"b\":[2,3]}", "{\"a\":1,\"b\":[2,3]}"),
                Arguments.of("{\"a\":1,\"b\":2}", "{\"b\":2,\"a\":1}"),
                Arguments.of("[]", "[]"),
                Arguments.of("\"text\"", "\"text\""),
                Arguments.of("null", "null"));
    }

    static Stream<Arguments> differences() {
        return Stream.of(
                // a member which differs
                Arguments.of("{\"a\":1}", "{\"a\":2}", "$.a"),
                Arguments.of("{\"a\":{\"b\":{\"c\":1}}}", "{\"a\":{\"b\":{\"c\":2}}}", "$.a.b.c"),
                Arguments.of("{\"a\":null}", "{\"a\":\"text\"}", "$.a"),
                Arguments.of("{\"a\":{}}", "{\"a\":[1]}", "$.a"),
                // a member which only one of the bodies has
                Arguments.of("{\"a\":1}", "{}", "$.a"),
                Arguments.of("{}", "{\"a\":1}", "$.a"),
                Arguments.of("[{\"a\":1}]", "[{}]", "$[0].a"),
                // the first differing member is reported, not a later one
                Arguments.of("{\"a\":1,\"b\":2}", "{\"a\":9,\"b\":9}", "$.a"),
                Arguments.of("{\"a\":1}", "{\"b\":1,\"a\":2}", "$.a"),
                Arguments.of("{\"a\":1}", "{\"b\":1,\"a\":1}", "$.b"),
                // an array of another length
                Arguments.of("[1]", "[1,2]", "$.length"),
                Arguments.of("[[1]]", "[[1,2]]", "$[0].length"),
                // an element which differs
                Arguments.of("[1,2]", "[1,3]", "$[1]"),
                Arguments.of("[{\"a\":1}]", "[{\"a\":2}]", "$[0].a"),
                Arguments.of("[[1],[2]]", "[[1],[3]]", "$[1][0]"),
                Arguments.of("{\"a\":[{\"b\":1},{\"b\":1}]}", "{\"a\":[{\"b\":1},{\"b\":2}]}", "$.a[1].b"),
                // bodies of another kind
                Arguments.of("{}", "[]", "$"),
                Arguments.of("1", "2", "$"),
                Arguments.of("\"a\"", "\"b\"", "$"));
    }

    private static JsonElement parse(final String json) {
        return JsonParser.parseString(json);
    }
}
