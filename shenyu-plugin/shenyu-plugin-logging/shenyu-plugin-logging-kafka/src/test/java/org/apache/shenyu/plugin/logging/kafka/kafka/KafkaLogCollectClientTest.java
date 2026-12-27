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

package org.apache.shenyu.plugin.logging.kafka.kafka;

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.fasterxml.jackson.databind.JsonNode;
import net.jpountz.lz4.LZ4Factory;
import org.apache.kafka.clients.producer.KafkaProducer;
import org.apache.kafka.clients.producer.ProducerRecord;
import org.apache.kafka.common.KafkaException;
import org.apache.kafka.common.errors.TimeoutException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.plugin.logging.common.client.AbstractLogConsumeClient;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.kafka.client.KafkaLogCollectClient;
import org.apache.shenyu.plugin.logging.kafka.config.KafkaLogCollectConfig;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Collectors;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The Test Case For KafkaLogCollectClient.
 */
public class KafkaLogCollectClientTest {

    private final PluginData pluginData = new PluginData();

    private final ShenyuRequestLog shenyuRequestLog = new ShenyuRequestLog();

    private KafkaLogCollectClient kafkaLogCollectClient;
    
    private KafkaLogCollectConfig.KafkaLogConfig globalLogConfig;

    @BeforeEach
    public void setUp() {
        this.kafkaLogCollectClient = new KafkaLogCollectClient();
        pluginData.setEnabled(true);
        pluginData.setConfig("{\"topic\":\"shenyu-access-logging\", \"bootstrapServer\":\"localhost:8082\"}");
        globalLogConfig = GsonUtils.getInstance().fromJson(pluginData.getConfig(), KafkaLogCollectConfig.KafkaLogConfig.class);
        globalLogConfig.setCompressAlg("LZ4");
        shenyuRequestLog.setClientIp("0.0.0.0");
        shenyuRequestLog.setPath("org/apache/shenyu/plugin/logging");
        shenyuRequestLog.setSelectorId("test-selector-id");
    }

    @Test
    public void testInitClientDoesNotSendRecord() {
        try (MockedConstruction<KafkaProducer> construction = mockConstruction(KafkaProducer.class)) {
            Assertions.assertTrue(kafkaLogCollectClient.initClient0(globalLogConfig));
            Assertions.assertEquals(1, construction.constructed().size());
            verify(construction.constructed().get(0)).partitionsFor("shenyu-access-logging");
            verify(construction.constructed().get(0), never()).send(any());
        }
        kafkaLogCollectClient.close0();
    }

    @Test
    public void testInitClientFailsWhenTopicMetadataIsUnavailable() {
        try (MockedConstruction<KafkaProducer> construction = mockConstruction(KafkaProducer.class,
                (mock, context) -> when(mock.partitionsFor("shenyu-access-logging")).thenThrow(new TimeoutException("metadata unavailable")))) {
            Assertions.assertFalse(kafkaLogCollectClient.initClient0(globalLogConfig));
            verify(construction.constructed().get(0)).close();
            verify(construction.constructed().get(0), never()).send(any());
        }
        kafkaLogCollectClient.close();
    }

    @Test
    public void testInitClientDoesNotLogThePassword() {
        globalLogConfig.setSecurityProtocol("SASL_SSL");
        globalLogConfig.setSaslMechanism("SCRAM-SHA-256");
        globalLogConfig.setUserName("test-user");
        globalLogConfig.setPassWord("test-password");
        Logger logger = (Logger) LoggerFactory.getLogger(AbstractLogConsumeClient.class);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        try (MockedConstruction<KafkaProducer> ignored = mockConstruction(KafkaProducer.class)) {
            Assertions.assertTrue(kafkaLogCollectClient.initClient0(globalLogConfig));
        } finally {
            logger.detachAppender(appender);
            kafkaLogCollectClient.close0();
        }
        String messages = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
        Assertions.assertTrue(messages.contains("shenyu-access-logging"), messages);
        Assertions.assertFalse(messages.contains("test-password"), messages);
    }

    @Test
    public void testCloseWhileABatchIsSent() {
        try (MockedConstruction<KafkaProducer> producers = mockConstruction(KafkaProducer.class,
                (producer, context) -> when(producer.send(any(), any())).thenAnswer(invocation -> {
                    kafkaLogCollectClient.close0();
                    return null;
                }))) {
            kafkaLogCollectClient.initClient0(globalLogConfig);
            KafkaProducer<?, ?> producer = producers.constructed().get(0);

            kafkaLogCollectClient.consume0(Arrays.asList(shenyuRequestLog, shenyuRequestLog));
            verify(producer, times(2)).send(any(), any());
            verify(producer).close();

            kafkaLogCollectClient.consume0(Collections.singletonList(shenyuRequestLog));
            verify(producer, times(2)).send(any(), any());
        }
    }

    @Test
    public void testPlainRecordSerializesLogOnce() {
        ShenyuRequestLog log = spy(shenyuRequestLog);
        String value = sendRecord(log, "none");
        verify(log).getRequestHeader();
        Assertions.assertEquals(JsonUtils.toJson(shenyuRequestLog), value);
    }

    @Test
    public void testPlainRecordRecoversFromTransientHeaderFailure() {
        AtomicInteger reads = new AtomicInteger();
        shenyuRequestLog.setRequestHeader(() -> {
            if (reads.incrementAndGet() == 1) {
                throw new IllegalStateException("temporary header failure");
            }
            return "recovered";
        });
        String value = sendRecord(shenyuRequestLog, "");
        Assertions.assertEquals("recovered", JsonUtils.toJsonNode(value).path("requestHeader").asText());
        Assertions.assertEquals(2, reads.get());
    }

    @Test
    public void testPlainRecordRetriesPersistentFailureOnlyOnce() {
        AtomicInteger reads = new AtomicInteger();
        shenyuRequestLog.setResponseHeader(() -> {
            reads.incrementAndGet();
            throw new IllegalStateException("persistent header failure");
        });
        Assertions.assertEquals(Constants.EMPTY_JSON, sendRecord(shenyuRequestLog, null));
        Assertions.assertEquals(2, reads.get());
    }

    @Test
    public void testLz4RecordPreservesUtf8Log() throws IOException {
        shenyuRequestLog.setRequestBody("café");
        byte[] expected = JsonUtils.toJson(shenyuRequestLog).getBytes(StandardCharsets.UTF_8);
        JsonNode envelope = JsonUtils.toJsonNode(sendRecord(shenyuRequestLog, " lz4 "));
        Assertions.assertEquals(expected.length, envelope.get("length").asInt());
        byte[] compressed = envelope.get("compressedData").binaryValue();
        Assertions.assertArrayEquals(expected, LZ4Factory.fastestInstance().fastDecompressor().decompress(compressed, expected.length));
    }

    private String sendRecord(final ShenyuRequestLog log, final String compression) {
        KafkaLogCollectConfig.KafkaLogConfig previous = KafkaLogCollectConfig.INSTANCE.getKafkaLogConfig();
        try (MockedConstruction<KafkaProducer> construction = mockConstruction(KafkaProducer.class)) {
            globalLogConfig.setCompressAlg(compression);
            KafkaLogCollectConfig.INSTANCE.setKafkaLogConfig(globalLogConfig);
            Assertions.assertTrue(kafkaLogCollectClient.initClient0(globalLogConfig));
            kafkaLogCollectClient.consume0(Collections.singletonList(log));
            ArgumentCaptor<ProducerRecord<String, String>> record = ArgumentCaptor.captor();
            verify(construction.constructed().get(0)).send(record.capture(), any());
            Assertions.assertEquals(globalLogConfig.getTopic(), record.getValue().topic());
            return record.getValue().value();
        } finally {
            KafkaLogCollectConfig.INSTANCE.setKafkaLogConfig(previous);
            kafkaLogCollectClient.close0();
        }
    }

    @Test
    public void testConsume0FlushesOncePerBatch() throws NoSuchFieldException, IllegalAccessException {
        KafkaProducer<String, String> producer = mock(KafkaProducer.class);
        setProducer(producer);
        kafkaLogCollectClient.consume0(Collections.singletonList(shenyuRequestLog));
        verify(producer).flush();
    }

    @Test
    public void testConsume0HandlesFlushFailure() throws NoSuchFieldException, IllegalAccessException {
        KafkaProducer<String, String> producer = mock(KafkaProducer.class);
        doThrow(new KafkaException("flush error")).when(producer).flush();
        setProducer(producer);
        Assertions.assertDoesNotThrow(() -> kafkaLogCollectClient.consume0(Collections.singletonList(shenyuRequestLog)));
        verify(producer).flush();
    }

    private void setProducer(final KafkaProducer<String, String> producer) throws NoSuchFieldException, IllegalAccessException {
        Field field = KafkaLogCollectClient.class.getDeclaredField("producer");
        field.setAccessible(true);
        field.set(kafkaLogCollectClient, producer);
    }
}
