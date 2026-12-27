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

package org.apache.shenyu.plugin.grpc.client;

import com.google.common.util.concurrent.FutureCallback;
import com.google.common.util.concurrent.Futures;
import com.google.common.util.concurrent.ListenableFuture;
import com.google.common.util.concurrent.MoreExecutors;
import com.google.protobuf.DynamicMessage;
import io.grpc.CallOptions;
import io.grpc.ClientCall;
import io.grpc.ForwardingClientCall;
import io.grpc.ForwardingClientCallListener;
import io.grpc.ManagedChannel;
import io.grpc.Metadata;
import io.grpc.MethodDescriptor;
import io.grpc.Status;
import io.grpc.stub.StreamObserver;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.convert.plugin.GrpcRegisterConfig;
import org.apache.shenyu.common.metrics.GrpcAggregationMetrics.Outcome;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.grpc.exception.ShenyuGrpcException;
import org.apache.shenyu.plugin.grpc.proto.CompleteObserver;
import org.apache.shenyu.plugin.grpc.proto.MessageWriter;
import org.apache.shenyu.plugin.grpc.proto.ShenyuGrpcCallRequest;
import org.apache.shenyu.plugin.grpc.proto.ShenyuGrpcResponse;
import org.apache.shenyu.plugin.grpc.proto.CompositeStreamObserver;
import org.apache.shenyu.protocol.grpc.message.JsonMessage;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.Closeable;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static io.grpc.stub.ClientCalls.asyncServerStreamingCall;
import static io.grpc.stub.ClientCalls.asyncUnaryCall;
import static io.grpc.stub.ClientCalls.asyncClientStreamingCall;
import static io.grpc.stub.ClientCalls.asyncBidiStreamingCall;

/**
 * The shenyu grpc client.
 */
public class ShenyuGrpcClient implements Closeable {
    
    private static final Logger LOG = LoggerFactory.getLogger(ShenyuGrpcClient.class);
    
    private final ManagedChannel channel;

    private final Object admissionLock = new Object();

    private final AtomicInteger activeCalls = new AtomicInteger();

    private final AtomicBoolean shutdownStarted = new AtomicBoolean();

    private volatile boolean retired;
    
    public ShenyuGrpcClient(final ManagedChannel channel) {
        this.channel = channel;
    }
    
    /**
     * Grpc call.
     *
     * @param metaData     metadata
     * @param callOptions  callOptions
     * @param requestJsons requestJsons
     * @param methodType   methodType
     * @return CompletableFuture future
     */
    public CompletableFuture<ShenyuGrpcResponse> call(final MetaData metaData,
                                                      final CallOptions callOptions,
                                                      final String requestJsons,
                                                      final MethodDescriptor.MethodType methodType) {
        List<DynamicMessage> jsonRequestList = StringUtils.isBlank(requestJsons)
                ? Collections.singletonList(JsonMessage.buildJsonMessage())
                : JsonMessage.buildJsonMessageList(GsonUtils.getInstance().toObjectMap(requestJsons));
        if (CollectionUtils.isEmpty(jsonRequestList)) {
            jsonRequestList = Collections.singletonList(JsonMessage.buildJsonMessage());
        }
        DynamicMessage jsonResponse = JsonMessage.buildJsonMessage();
        
        MethodDescriptor<DynamicMessage, DynamicMessage> jsonMarshallerMethodDescriptor = JsonMessage.createJsonMarshallerMethodDescriptor(metaData.getServiceName(),
                metaData.getMethodName(),
                methodType,
                jsonRequestList.get(0),
                jsonResponse);
        
        ShenyuGrpcResponse shenyuGrpcResponse = new ShenyuGrpcResponse();
        Optional<GrpcRegisterConfig> budget = Optional.ofNullable(Singleton.INST.get(GrpcRegisterConfig.class));
        MessageWriter<DynamicMessage> streamObserver = MessageWriter.newInstance(shenyuGrpcResponse,
                budget.map(GrpcRegisterConfig::getMaxAggregatedResultCount).orElse(0L),
                budget.map(GrpcRegisterConfig::getMaxAggregatedResultBytes).orElse(0L));
        
        ShenyuGrpcCallRequest callParams = new ShenyuGrpcCallRequest();
        callParams.setMethodDescriptor(jsonMarshallerMethodDescriptor);
        callParams.setChannel(channel);
        callParams.setCallOptions(callOptions);
        callParams.setResponseObserver(streamObserver);
        callParams.setRequests(jsonRequestList);
        
        ListenableFuture<Void> invocation = this.invoke(callParams);
        CompletableFuture<ShenyuGrpcResponse> result = new CompletableFuture<>();
        streamObserver.getOverflowFuture().thenAccept(failure -> {
            if (result.completeExceptionally(failure)) {
                invocation.cancel(true);
            }
        });
        Futures.addCallback(invocation, new FutureCallback<>() {
            @Override
            public void onSuccess(final Void ignored) {
                ShenyuGrpcException overflow = streamObserver.getOverflowFuture().getNow(null);
                if (Objects.nonNull(overflow)) {
                    result.completeExceptionally(overflow);
                } else {
                    result.complete(shenyuGrpcResponse);
                }
            }

            @Override
            public void onFailure(final Throwable throwable) {
                ShenyuGrpcException overflow = streamObserver.getOverflowFuture().getNow(null);
                if (Objects.nonNull(overflow)) {
                    result.completeExceptionally(overflow);
                } else {
                    result.completeExceptionally(new ShenyuGrpcException(
                            "Caught exception while waiting for rpc :{ " + throwable.getMessage() + "}", throwable));
                }
            }
        }, MoreExecutors.directExecutor());
        result.whenComplete((ignored, throwable) -> {
            if (result.isCancelled()) {
                streamObserver.discardResults();
                streamObserver.recordMetrics(Outcome.CANCELLED);
                invocation.cancel(true);
                return;
            }
            streamObserver.recordMetrics(terminalOutcome(throwable, streamObserver.getOverflowFuture().getNow(null)));
        });
        return result;
    }
    
    /**
     * Grpc call.
     *
     * @param callParams callParams
     * @return ListenableFuture future
     */
    public ListenableFuture<Void> invoke(final ShenyuGrpcCallRequest callParams) {
        try {
            ensureActive();
            return startInvocation(callParams);
        } catch (RetiredClientException ex) {
            return Futures.immediateFailedFuture(ex);
        }
    }

    private ListenableFuture<Void> startInvocation(final ShenyuGrpcCallRequest callParams) {
        MethodDescriptor.MethodType methodType = callParams.getMethodDescriptor().getType();
        List<DynamicMessage> requestList = callParams.getRequests();
        
        StreamObserver<DynamicMessage> responseObserver = callParams.getResponseObserver();
        CompleteObserver<DynamicMessage> doneObserver = new CompleteObserver<>();
        StreamObserver<DynamicMessage> compositeObserver = CompositeStreamObserver.of(responseObserver, doneObserver);

        ClientCall<DynamicMessage, DynamicMessage> call = createGuardedCall(callParams);
        ListenableFuture<Void> completion = doneObserver.getCompletionFuture();
        completion.addListener(() -> {
            if (completion.isCancelled()) {
                call.cancel("Gateway gRPC invocation cancelled", null);
            }
        }, MoreExecutors.directExecutor());
        if (responseObserver instanceof MessageWriter) {
            // allow the aggregator to cancel the RPC when a response budget is exhausted.
            @SuppressWarnings("unchecked")
            MessageWriter<DynamicMessage> writer = (MessageWriter<DynamicMessage>) responseObserver;
            writer.bindCall(call);
        }

        StreamObserver<DynamicMessage> requestObserver;
        switch (methodType) {
            case UNARY:
                asyncUnaryCall(call, requestList.get(0), compositeObserver);
                return doneObserver.getCompletionFuture();
            case SERVER_STREAMING:
                asyncServerStreamingCall(call, requestList.get(0), compositeObserver);
                return doneObserver.getCompletionFuture();
            case CLIENT_STREAMING:
                StreamingResponseObserver clientStreamingObserver = new StreamingResponseObserver(compositeObserver, requestList);
                requestObserver = asyncClientStreamingCall(call, clientStreamingObserver);
                startStreaming(doneObserver, requestObserver, clientStreamingObserver, requestList);
                return doneObserver.getCompletionFuture();
            case BIDI_STREAMING:
                StreamingResponseObserver bidiStreamingObserver = new StreamingResponseObserver(compositeObserver, requestList);
                requestObserver = asyncBidiStreamingCall(call, bidiStreamingObserver);
                startStreaming(doneObserver, requestObserver, bidiStreamingObserver, requestList);
                return doneObserver.getCompletionFuture();
            default:
                LOG.info("Unknown methodType:{}", methodType);
                return null;
        }
    }

    static Outcome terminalOutcome(final Throwable error, final ShenyuGrpcException overflow) {
        if (Objects.isNull(error)) {
            return Outcome.SUCCESS;
        }
        if (error == overflow || (Objects.nonNull(overflow) && ExceptionUtils.getThrowableList(error).contains(overflow))) {
            return Outcome.OVERFLOW;
        }
        return Status.fromThrowable(error).getCode() == Status.Code.DEADLINE_EXCEEDED ? Outcome.DEADLINE : Outcome.ERROR;
    }

    private void startStreaming(final CompleteObserver<DynamicMessage> doneObserver,
                                final StreamObserver<DynamicMessage> requestObserver,
                                final StreamingResponseObserver streamingObserver,
                                final List<DynamicMessage> requestList) {
        if (streamingObserver.start()) {
            doneObserver.getCompletionFuture().addListener(streamingObserver::terminate, MoreExecutors.directExecutor());
            return;
        }
        requestList.forEach(requestObserver::onNext);
        requestObserver.onCompleted();
    }
    
    @Override
    public void close() {
        stopAdmission();
        if (shutdownStarted.compareAndSet(false, true)) {
            channel.shutdown();
        }
    }

    /**
     * Reject further calls before this client is unpublished by the registry.
     */
    public void stopAdmission() {
        synchronized (admissionLock) {
            retired = true;
        }
    }

    /**
     * Cancel outstanding calls and shut down this channel.
     */
    public void forceShutdown() {
        channel.shutdownNow();
    }

    /**
     * Return whether the channel has released all transport resources.
     *
     * @return channel termination state
     */
    public boolean isTerminated() {
        return channel.isTerminated();
    }

    /**
     * Count admitted RPCs whose transport has not delivered its terminal status.
     *
     * @return number of active calls
     */
    public int activeCalls() {
        return activeCalls.get();
    }
    
    private ClientCall<DynamicMessage, DynamicMessage> createGuardedCall(final ShenyuGrpcCallRequest callParams) {
        ClientCall<DynamicMessage, DynamicMessage> transport = callParams.getChannel().newCall(
                callParams.getMethodDescriptor(), callParams.getCallOptions());
        AtomicBoolean cancelled = new AtomicBoolean();
        return new ForwardingClientCall.SimpleForwardingClientCall<>(transport) {
            @Override
            public void start(final Listener<DynamicMessage> responseListener, final Metadata headers) {
                synchronized (admissionLock) {
                    if (!retired) {
                        startLeasedCall(transport, responseListener, headers);
                        return;
                    }
                }
                // A prepared call can keep the channel from shutting down while name resolution is pending.
                RetiredClientException retirement = new RetiredClientException();
                try {
                    cancel(retirement.getMessage(), retirement);
                } catch (RuntimeException cancellationFailure) {
                    retirement.addSuppressed(cancellationFailure);
                }
                throw retirement;
            }

            @Override
            public void cancel(final String message, final Throwable cause) {
                // Downstream cancellation and aggregate overflow share one transport cleanup.
                if (cancelled.compareAndSet(false, true)) {
                    super.cancel(message, cause);
                }
            }
        };
    }

    private void startLeasedCall(final ClientCall<DynamicMessage, DynamicMessage> transport,
                                 final ClientCall.Listener<DynamicMessage> listener, final Metadata headers) {
        AtomicBoolean released = new AtomicBoolean();
        activeCalls.incrementAndGet();
        boolean started = false;
        try {
            transport.start(new ForwardingClientCallListener.SimpleForwardingClientCallListener<>(listener) {
                @Override
                public void onClose(final Status status, final Metadata trailers) {
                    releaseCall(released);
                    super.onClose(status, trailers);
                }
            }, headers);
            started = true;
        } finally {
            if (!started) {
                releaseCall(released);
            }
        }
    }

    private void releaseCall(final AtomicBoolean released) {
        if (released.compareAndSet(false, true)) {
            activeCalls.decrementAndGet();
        }
    }

    private void ensureActive() {
        if (retired) {
            throw new RetiredClientException();
        }
    }

    private static final class RetiredClientException extends ShenyuGrpcException {

        private RetiredClientException() {
            super("gRPC client is retired");
        }
    }
}
