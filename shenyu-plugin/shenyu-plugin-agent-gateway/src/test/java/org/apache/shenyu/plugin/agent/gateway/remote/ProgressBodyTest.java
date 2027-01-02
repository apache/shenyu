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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.databind.node.IntNode;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpProgress;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.http.HttpHeaders;
import java.net.http.HttpResponse;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletionException;
import java.util.concurrent.Flow;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ProgressBodyTest {

    private static final String UPDATE = "data: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\","
            + "\"params\":{\"progressToken\":\"up\",\"progress\":1,\"message\":\"客户\"}}\n\n";

    private static final String FINAL = "data: {\"jsonrpc\":\"2.0\",\"id\":\"up\",\"result\":{}}\n\n";

    private final AgentMcpProgress progress = mock(AgentMcpProgress.class);

    private final Flow.Subscription subscription = mock(Flow.Subscription.class);

    private ProgressBody body() {
        return body(200, "text/event-stream");
    }

    private ProgressBody body(final int status, final String type) {
        HttpResponse.ResponseInfo info = mock(HttpResponse.ResponseInfo.class);
        when(info.statusCode()).thenReturn(status);
        when(info.headers()).thenReturn(HttpHeaders.of(Map.of("Content-Type", List.of(type)), (key, value) -> true));
        ProgressBody subscriber = new ProgressBody(info, "up", progress);
        subscriber.onSubscribe(subscription);
        return subscriber;
    }

    @ParameterizedTest
    @CsvSource({"200,application/json", "503,text/event-stream"})
    void rejectsIncompatibleUpstreamBeforeReadingTheBody(final int status, final String type) {
        ProgressBody body = body(status, type);
        verify(subscription).cancel();
        CompletionException error = assertThrows(CompletionException.class, () -> body.getBody().toCompletableFuture().join());
        assertInstanceOf(AgentMcpProgress.UpstreamStreamException.class, error.getCause());
    }

    @Test
    void joinsMultipleDataLinesInOneMessageEvent() {
        ProgressBody body = body();
        String input = "event: message\n" + UPDATE.replace(",\"method\"", ",\ndata: \"method\"") + FINAL;
        body.onNext(List.of(ByteBuffer.wrap(input.getBytes(StandardCharsets.UTF_8))));
        body.onComplete();
        verify(progress).publish(IntNode.valueOf(1), null);
        assertArrayEquals(FINAL.getBytes(StandardCharsets.UTF_8), body.getBody().toCompletableFuture().join());
    }

    @ParameterizedTest
    @CsvSource({"9007199254740992,9007199254740993", "1,1.00000000000000001", "0,1e-400"})
    void preservesDistinctIncreasingProgress(final String first, final String second) throws Exception {
        ProgressBody body = body();
        String input = UPDATE.replace(":1,", ":" + first + ",") + UPDATE.replace(":1,", ":" + second + ",") + FINAL;
        body.onNext(List.of(ByteBuffer.wrap(input.getBytes(StandardCharsets.UTF_8))));
        body.onComplete();
        assertArrayEquals(FINAL.getBytes(StandardCharsets.UTF_8), body.getBody().toCompletableFuture().join());
        verify(progress).publish(RemoteMcpHttpSupport.JSON.readTree(first), null);
        verify(progress).publish(RemoteMcpHttpSupport.JSON.readTree(second), null);
    }

    @Test
    void deliversSplitUtf8AndCrLfBeforeCompletion() {
        ProgressBody body = body();
        byte[] input = ((char) 0xFEFF + UPDATE + ": keepalive\n\n").replace("\n", "\r\n").getBytes(StandardCharsets.UTF_8);
        for (byte value : input) {
            body.onNext(List.of(ByteBuffer.wrap(new byte[]{value})));
        }
        verify(progress).publish(IntNode.valueOf(1), null);
        byte[] terminal = FINAL.getBytes(StandardCharsets.UTF_8);
        body.onNext(List.of(ByteBuffer.wrap(terminal)));
        body.onComplete();
        assertArrayEquals(terminal, body.getBody().toCompletableFuture().join());
    }

    @ParameterizedTest
    @ValueSource(strings = {"token", "repeat", "wrong-method", "wrong-event", "bad-json", "late-bom", "oversize", "duplicate-final", "after-final", "id", "count", "total-bytes"})
    void rejectsInvalidOrExcessiveStreamsAndCancelsTheirSubscription(final String kind) {
        ProgressBody body = body();
        String input = switch (kind) {
            case "token" -> UPDATE.replace("up\"", "other\"");
            case "repeat" -> UPDATE + UPDATE;
            case "wrong-event" -> "event: ping\n" + UPDATE;
            case "wrong-method" -> UPDATE.replace("notifications/progress", "notifications/other");
            case "bad-json" -> "data: [}\n\n";
            case "late-bom" -> ": keepalive\n\n" + (char) 0xFEFF + UPDATE.replace("\n\n", "\ndata:\n\n");
            case "oversize" -> "x".repeat(8193);
            case "duplicate-final" -> FINAL + FINAL;
            case "after-final" -> FINAL + UPDATE;
            case "id" -> UPDATE.replace("\"method\":", "\"id\":1,\"method\":");
            case "count" -> java.util.stream.IntStream.range(0, 129).mapToObj(i -> UPDATE.replace(":1,", ":" + i + ",")).collect(java.util.stream.Collectors.joining());
            default -> (":" + "x".repeat(4096) + "\n\n").repeat(17);
        };
        body.onNext(List.of(ByteBuffer.wrap(input.getBytes(StandardCharsets.UTF_8))));
        verify(subscription).cancel();
        assertThrows(CompletionException.class, () -> body.getBody().toCompletableFuture().join());
    }

    @ParameterizedTest
    @ValueSource(strings = {"1.0", "0.99999999999999999", "1e400"})
    void stillRejectsEqualDecreasingAndOutOfRangeProgress(final String second) {
        ProgressBody body = body();
        String input = UPDATE + UPDATE.replace(":1,", ":" + second + ",") + FINAL;
        body.onNext(List.of(ByteBuffer.wrap(input.getBytes(StandardCharsets.UTF_8))));
        verify(subscription).cancel();
        assertThrows(CompletionException.class, () -> body.getBody().toCompletableFuture().join());
    }

    @Test
    void rejectsMissingTerminalAndTruncatedFrame() {
        for (String input : List.of(UPDATE, FINAL + "data: ")) {
            ProgressBody body = body();
            body.onNext(List.of(ByteBuffer.wrap(input.getBytes(StandardCharsets.UTF_8))));
            body.onComplete();
            assertThrows(CompletionException.class, () -> body.getBody().toCompletableFuture().join());
        }
    }
}
