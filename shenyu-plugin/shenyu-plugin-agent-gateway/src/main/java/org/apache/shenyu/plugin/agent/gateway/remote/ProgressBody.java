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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpProgress;

import java.io.ByteArrayOutputStream;
import java.math.BigDecimal;
import java.net.HttpURLConnection;
import java.net.http.HttpResponse;
import java.nio.ByteBuffer;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.Flow;

/** Incrementally validates the response to one native tools/call. Only its final frame is retained. */
final class ProgressBody implements HttpResponse.BodySubscriber<byte[]> {

    private static final int MAX_FRAME_BYTES = 8192;

    private static final int MAX_STREAM_BYTES = 65536;

    private static final int MAX_EVENTS = 128;

    private final int responseBytes;

    private final String id;

    private final AgentMcpProgress progress;

    private final CompletableFuture<byte[]> result = new CompletableFuture<>();

    private final ByteArrayOutputStream frame = new ByteArrayOutputStream();

    private final boolean supported;

    private Flow.Subscription subscription;

    private byte[] terminal;

    private BigDecimal previous;

    private int bytes;

    private int events;

    private boolean carriageReturn;

    private boolean lineEmpty = true;

    private boolean firstFrame = true;

    ProgressBody(final HttpResponse.ResponseInfo info, final String id, final AgentMcpProgress progress) {
        this(info, id, progress, MAX_STREAM_BYTES);
    }

    ProgressBody(final HttpResponse.ResponseInfo info, final String id, final AgentMcpProgress progress, final int responseBytes) {
        this.responseBytes = responseBytes;
        this.id = id;
        this.progress = progress;
        boolean eventStream;
        try {
            eventStream = "text/event-stream".equals(RemoteMcpHttpSupport.parseMediaType(info.headers().allValues("Content-Type")));
        } catch (IllegalArgumentException ignored) {
            eventStream = false;
        }
        supported = info.statusCode() == HttpURLConnection.HTTP_OK && eventStream;
    }

    @Override
    public CompletionStage<byte[]> getBody() {
        return result;
    }

    @Override
    public void onSubscribe(final Flow.Subscription value) {
        subscription = value;
        if (supported) {
            value.request(1);
        } else {
            fail(new AgentMcpProgress.UpstreamStreamException());
        }
    }

    @Override
    public void onNext(final List<ByteBuffer> buffers) {
        try {
            for (ByteBuffer buffer : buffers) {
                while (buffer.hasRemaining()) {
                    accept(buffer.get());
                }
            }
            subscription.request(1);
        } catch (RuntimeException error) {
            fail(error);
        }
    }

    private void accept(final byte value) {
        if (++bytes > responseBytes) {
            throw new IllegalArgumentException("Response byte limit");
        }
        if (bytes > MAX_STREAM_BYTES || frame.size() >= MAX_FRAME_BYTES) {
            throw new IllegalArgumentException("Upstream progress byte limit");
        }
        if (carriageReturn && value == '\n') {
            carriageReturn = false;
            return;
        }
        carriageReturn = value == '\r';
        if (!carriageReturn && value != '\n') {
            frame.write(value);
            lineEmpty = false;
            return;
        }
        frame.write('\n');
        if (lineEmpty) {
            finishFrame();
            frame.reset();
        }
        lineEmpty = true;
    }

    private void finishFrame() {
        byte[] data = frame.toByteArray();
        ObjectNode envelope = RemoteMcpHttpSupport.progressEnvelope(data, firstFrame);
        firstFrame = false;
        if (Objects.isNull(envelope)) {
            return;
        }
        if (++events > MAX_EVENTS || Objects.nonNull(terminal)) {
            throw new IllegalArgumentException("Unexpected upstream progress event");
        }
        if (!envelope.has("method")) {
            terminal = data;
            return;
        }
        if (!"notifications/progress".equals(envelope.path("method").textValue()) || !"2.0".equals(envelope.path("jsonrpc").textValue())
                || hasResponseFields(envelope)) {
            throw new IllegalArgumentException("Unsupported upstream notification");
        }
        emit(envelope.path("params"));
    }

    private boolean hasResponseFields(final ObjectNode envelope) {
        return envelope.has("id") || envelope.has("result") || envelope.has("error");
    }

    private void emit(final JsonNode params) {
        JsonNode amount = params.path("progress");
        JsonNode total = params.get("total");
        if (!id.equals(params.path("progressToken").textValue()) || !finite(amount) || Objects.nonNull(previous) && amount.decimalValue().compareTo(previous) <= 0) {
            throw new IllegalArgumentException("Invalid upstream progress");
        }
        if (Objects.nonNull(total) && !finite(total)) {
            throw new IllegalArgumentException("Invalid upstream progress total");
        }
        previous = amount.decimalValue();
        progress.publish(amount, total);
    }

    private boolean finite(final JsonNode value) {
        return value.isNumber() && Double.isFinite(value.doubleValue());
    }

    private void fail(final RuntimeException error) {
        result.completeExceptionally(error);
        subscription.cancel();
    }

    @Override
    public void onError(final Throwable error) {
        result.completeExceptionally(error);
    }

    @Override
    public void onComplete() {
        if (frame.size() > 0 || Objects.isNull(terminal)) {
            result.completeExceptionally(new IllegalArgumentException("Incomplete upstream progress stream"));
        } else {
            result.complete(terminal);
        }
    }
}
