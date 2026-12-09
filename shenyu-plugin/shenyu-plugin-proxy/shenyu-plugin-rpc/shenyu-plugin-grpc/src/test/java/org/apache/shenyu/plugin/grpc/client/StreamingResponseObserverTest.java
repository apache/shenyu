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

import com.google.protobuf.DynamicMessage;
import io.grpc.stub.ClientCallStreamObserver;
import io.grpc.stub.StreamObserver;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link StreamingResponseObserver}.
 */
public final class StreamingResponseObserverTest {

    @Test
    @SuppressWarnings("unchecked")
    public void testStartAndTerminateBeforeBeforeStartAreSafeNoOps() {
        StreamObserver<DynamicMessage> delegate = mock(StreamObserver.class);
        DynamicMessage request = mock(DynamicMessage.class);
        StreamingResponseObserver observer = new StreamingResponseObserver(delegate, List.of(request));

        assertFalse(observer.start());
        observer.terminate();
        verifyNoInteractions(delegate);

        // An early terminate must not consume the requests: the sender installed by beforeStart still drains them.
        ClientCallStreamObserver<DynamicMessage> requestStream = mock(ClientCallStreamObserver.class);
        when(requestStream.isReady()).thenReturn(true);
        observer.beforeStart(requestStream);
        assertTrue(observer.start());
        verify(requestStream).onNext(request);
        verify(requestStream).onCompleted();
        verifyNoInteractions(delegate);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testBeforeStartAndStartDrainRequestsAndForwardOnNext() {
        StreamObserver<DynamicMessage> delegate = mock(StreamObserver.class);
        DynamicMessage req1 = mock(DynamicMessage.class);
        DynamicMessage req2 = mock(DynamicMessage.class);
        ClientCallStreamObserver<DynamicMessage> requestStream = mock(ClientCallStreamObserver.class);
        when(requestStream.isReady()).thenReturn(true);

        StreamingResponseObserver observer = new StreamingResponseObserver(delegate, List.of(req1, req2));
        observer.beforeStart(requestStream);
        assertTrue(observer.start());

        verify(requestStream).onNext(req1);
        verify(requestStream).onNext(req2);
        verify(requestStream).onCompleted();

        DynamicMessage resp = mock(DynamicMessage.class);
        observer.onNext(resp);
        verify(delegate).onNext(resp);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOnErrorAndOnCompletedTerminateSenderAndForwardSignal() {
        StreamObserver<DynamicMessage> delegate = mock(StreamObserver.class);
        DynamicMessage pending = mock(DynamicMessage.class);
        AtomicBoolean ready = new AtomicBoolean(false);
        ClientCallStreamObserver<DynamicMessage> requestStream = mock(ClientCallStreamObserver.class);
        when(requestStream.isReady()).thenAnswer(inv -> ready.get());
        ArgumentCaptor<Runnable> onReadyCaptor = ArgumentCaptor.forClass(Runnable.class);

        StreamingResponseObserver errorObserver = new StreamingResponseObserver(delegate, List.of(pending));
        errorObserver.beforeStart(requestStream);
        verify(requestStream).setOnReadyHandler(onReadyCaptor.capture());

        RuntimeException failure = new RuntimeException("upstream failed");
        errorObserver.onError(failure);
        verify(delegate).onError(failure);

        ready.set(true);
        onReadyCaptor.getValue().run();
        verify(requestStream, never()).onNext(any());

        StreamObserver<DynamicMessage> completedDelegate = mock(StreamObserver.class);
        ClientCallStreamObserver<DynamicMessage> completedStream = mock(ClientCallStreamObserver.class);
        when(completedStream.isReady()).thenReturn(false);
        ArgumentCaptor<Runnable> completedReadyCaptor = ArgumentCaptor.forClass(Runnable.class);

        StreamingResponseObserver completedObserver = new StreamingResponseObserver(completedDelegate, List.of(pending));
        completedObserver.beforeStart(completedStream);
        verify(completedStream).setOnReadyHandler(completedReadyCaptor.capture());
        completedObserver.onCompleted();
        verify(completedDelegate).onCompleted();

        when(completedStream.isReady()).thenReturn(true);
        completedReadyCaptor.getValue().run();
        verify(completedStream, never()).onNext(any());
    }
}
