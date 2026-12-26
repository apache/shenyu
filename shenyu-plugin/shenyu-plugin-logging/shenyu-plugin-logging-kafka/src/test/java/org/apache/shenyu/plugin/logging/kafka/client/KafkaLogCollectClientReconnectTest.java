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

package org.apache.shenyu.plugin.logging.kafka.client;

import org.apache.kafka.clients.CommonClientConfigs;
import org.apache.kafka.clients.producer.KafkaProducer;
import org.apache.kafka.clients.producer.ProducerRecord;
import org.apache.kafka.common.KafkaException;
import org.apache.kafka.common.errors.TimeoutException;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.kafka.config.KafkaLogCollectConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Properties;
import java.util.Queue;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockingDetails;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * A Kafka that cannot be reached when the configuration arrives must not disable logging for good.
 */
class KafkaLogCollectClientReconnectTest {

    private static final long WAIT_MILLIS = 5_000L;

    private static final String BROKER = "kafka:9092";

    private static final String REMOVED_BROKER = "removed:9092";

    /** The producers created for BROKER, in this order. Any other producer cannot reach its broker. */
    private final Queue<Supplier<KafkaProducer<String, String>>> producers = new ConcurrentLinkedQueue<>();

    private final List<String> attempts = new CopyOnWriteArrayList<>();

    private final CountDownLatch connecting = new CountDownLatch(1);

    private final CountDownLatch connectionFails = new CountDownLatch(1);

    private final AtomicInteger starts = new AtomicInteger();

    private volatile RuntimeException startFailure;

    private final KafkaLogCollectClient client = new KafkaLogCollectClient(20L) {
        @Override
        KafkaProducer<String, String> createProducer(final Properties props) {
            String server = props.getProperty(CommonClientConfigs.BOOTSTRAP_SERVERS_CONFIG);
            attempts.add(server);
            return BROKER.equals(server) && !producers.isEmpty() ? producers.remove().get() : unreachable();
        }

        @Override
        protected void markStarted() {
            starts.incrementAndGet();
            super.markStarted();
            if (Objects.nonNull(startFailure)) {
                throw startFailure;
            }
        }
    };

    @AfterEach
    void tearDown() {
        client.close();
    }

    @Test
    void sendsLogsOnceTheBrokerIsBack() throws Exception {
        KafkaProducer<String, String> down = unreachable();
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        producers.add(() -> down);
        // the first retry fails as well
        producers.add(KafkaLogCollectClientReconnectTest::unreachable);
        producers.add(() -> up);

        client.initClient(config(BROKER, "orders"));
        client.consume(Collections.singletonList(log()));
        verify(down).close();
        verify(down, never()).send(any(), any());

        assertSendsTo(up, "orders");
    }

    @Test
    void sendsLogsOnceTheBrokerHostCanBeResolved() throws Exception {
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        producers.add(() -> {
            throw new KafkaException("Failed to construct kafka producer");
        });
        producers.add(() -> up);

        client.initClient(config(BROKER, "orders"));

        assertSendsTo(up, "orders");
    }

    @Test
    void closeStopsReconnecting() throws Exception {
        KafkaProducer<String, String> retried = unreachable();
        producers.add(KafkaLogCollectClientReconnectTest::unreachable);
        producers.add(() -> retried);
        client.initClient(config(BROKER, "orders"));
        verify(retried, timeout(WAIT_MILLIS)).close();

        client.close();
        int attemptsBeforeClose = attempts.size();
        Thread.sleep(200L);

        assertEquals(attemptsBeforeClose, attempts.size());
    }

    @Test
    void newConfigurationReplacesTheOneBeingRetried() throws Exception {
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        producers.add(() -> up);
        client.initClient(config(REMOVED_BROKER, "orders"));

        client.initClient(config(BROKER, "payments"));
        attempts.clear();
        Thread.sleep(200L);

        assertFalse(attempts.contains(REMOVED_BROKER));
        assertSendsTo(up, "payments");
    }

    @Test
    void closeDuringTheFirstAttemptStopsReconnecting() throws Exception {
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        producers.add(this::unreachableOnceReleased);
        producers.add(() -> up);

        duringTheFirstAttempt(client::close);
        Thread.sleep(200L);

        assertEquals(1, attempts.size());
        assertEquals(0, starts.get());
        client.consume(Collections.singletonList(log()));
        verify(up, never()).send(any(), any());
    }

    @Test
    void newConfigurationDuringTheFirstAttemptIsKept() throws Exception {
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        KafkaProducer<String, String> stale = mock(KafkaProducer.class);
        producers.add(this::unreachableOnceReleased);
        producers.add(() -> up);
        producers.add(() -> stale);

        duringTheFirstAttempt(() -> client.initClient(config(BROKER, "payments")));
        Thread.sleep(200L);

        assertEquals(2, attempts.size());
        assertEquals(1, starts.get());
        assertSendsTo(up, "payments");
        verify(up, never()).close();
    }

    @Test
    void unexpectedConnectionErrorStopsReconnecting() throws Exception {
        KafkaProducer<String, String> broken = mock(KafkaProducer.class);
        when(broken.partitionsFor(anyString())).thenThrow(new IllegalStateException("unexpected"));
        producers.add(KafkaLogCollectClientReconnectTest::unreachable);
        producers.add(() -> broken);

        client.initClient(config(BROKER, "orders"));

        verify(broken, timeout(WAIT_MILLIS)).close();
        Thread.sleep(200L);
        assertEquals(2, attempts.size());
        assertEquals(0, starts.get());
    }

    @Test
    void errorWhileStartingAfterAReconnectClosesTheClient() throws Exception {
        KafkaProducer<String, String> up = mock(KafkaProducer.class);
        startFailure = new IllegalStateException("Shutdown in progress");
        producers.add(KafkaLogCollectClientReconnectTest::unreachable);
        producers.add(() -> up);

        client.initClient(config(BROKER, "orders"));

        verify(up, timeout(WAIT_MILLIS)).close();
        client.consume(Collections.singletonList(log()));
        verify(up, never()).send(any(), any());
    }

    /** Calls the client while another thread is still in its first attempt, which then fails. */
    private void duringTheFirstAttempt(final Runnable call) throws InterruptedException {
        Thread first = new Thread(() -> client.initClient(config(BROKER, "orders")));
        first.start();
        assertTrue(connecting.await(WAIT_MILLIS, TimeUnit.MILLISECONDS));
        Thread second = new Thread(call);
        second.start();
        long deadline = System.currentTimeMillis() + WAIT_MILLIS;
        while (second.getState() != Thread.State.BLOCKED && System.currentTimeMillis() < deadline) {
            Thread.sleep(1L);
        }
        assertEquals(Thread.State.BLOCKED, second.getState());
        connectionFails.countDown();
        first.join(WAIT_MILLIS);
        second.join(WAIT_MILLIS);
    }

    private KafkaProducer<String, String> unreachableOnceReleased() {
        KafkaProducer<String, String> producer = mock(KafkaProducer.class);
        when(producer.partitionsFor(anyString())).thenAnswer(call -> {
            connecting.countDown();
            connectionFails.await(WAIT_MILLIS, TimeUnit.MILLISECONDS);
            throw new TimeoutException("Topic not present in metadata after 60000 ms.");
        });
        return producer;
    }

    private void assertSendsTo(final KafkaProducer<String, String> producer, final String topic) throws Exception {
        verify(producer, timeout(WAIT_MILLIS)).partitionsFor(topic);
        ArgumentCaptor<ProducerRecord<String, String>> record = ArgumentCaptor.captor();
        long deadline = System.currentTimeMillis() + WAIT_MILLIS;
        while (mockingDetails(producer).getInvocations().stream().noneMatch(call -> "send".equals(call.getMethod().getName()))
                && System.currentTimeMillis() < deadline) {
            client.consume(Collections.singletonList(log()));
            Thread.sleep(10L);
        }
        verify(producer).send(record.capture(), any());
        assertEquals(topic, record.getValue().topic());
    }

    private static KafkaProducer<String, String> unreachable() {
        KafkaProducer<String, String> producer = mock(KafkaProducer.class);
        when(producer.partitionsFor(anyString())).thenThrow(new TimeoutException("Topic not present in metadata after 60000 ms."));
        return producer;
    }

    private static KafkaLogCollectConfig.KafkaLogConfig config(final String server, final String topic) {
        KafkaLogCollectConfig.KafkaLogConfig config = new KafkaLogCollectConfig.KafkaLogConfig();
        config.setBootstrapServer(server);
        config.setTopic(topic);
        return config;
    }

    private static ShenyuRequestLog log() {
        ShenyuRequestLog log = new ShenyuRequestLog();
        log.setSelectorId("selector");
        return log;
    }
}
