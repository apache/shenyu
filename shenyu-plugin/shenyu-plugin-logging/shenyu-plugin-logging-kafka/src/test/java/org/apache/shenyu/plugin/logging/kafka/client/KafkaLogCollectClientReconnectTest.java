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
import java.util.Properties;
import java.util.Queue;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.function.Supplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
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

    private final KafkaLogCollectClient client = new KafkaLogCollectClient(20L) {
        @Override
        KafkaProducer<String, String> createProducer(final Properties props) {
            String server = props.getProperty(CommonClientConfigs.BOOTSTRAP_SERVERS_CONFIG);
            attempts.add(server);
            return BROKER.equals(server) && !producers.isEmpty() ? producers.remove().get() : unreachable();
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
