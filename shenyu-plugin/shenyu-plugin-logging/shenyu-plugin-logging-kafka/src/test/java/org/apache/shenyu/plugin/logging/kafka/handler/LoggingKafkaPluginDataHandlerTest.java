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

package org.apache.shenyu.plugin.logging.kafka.handler;

import org.apache.kafka.clients.producer.KafkaProducer;
import org.apache.kafka.clients.producer.ProducerRecord;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.logging.common.collector.AbstractLogCollector;
import org.apache.shenyu.plugin.logging.common.collector.LogCollector;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.common.handler.AbstractLogPluginDataHandler;
import org.apache.shenyu.plugin.logging.kafka.cache.KafkaClientCache;
import org.apache.shenyu.plugin.logging.kafka.client.KafkaLogCollectClient;
import org.apache.shenyu.plugin.logging.kafka.collector.KafkaLogCollector;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.verify;

/**
 * The Test Case For LoggingKafkaPluginDataHandler.
 */
public class LoggingKafkaPluginDataHandlerTest {

    private static final long DRAIN_TIMEOUT_MILLIS = 5000L;

    private static final long POLL_INTERVAL_MILLIS = 50L;

    private final SelectorData selectorData = new SelectorData();

    private final ConditionData conditionData = new ConditionData();

    private final PluginData pluginData = new PluginData();

    private LoggingKafkaPluginDataHandler loggingKafkaPluginDataHandler;

    @BeforeEach
    public void setUp() {
        this.loggingKafkaPluginDataHandler = new LoggingKafkaPluginDataHandler();
        selectorData.setId("1");
        selectorData.setType(1);
        selectorData.setHandle("{\"topic\":\"test\", \"sampleRate\":\"1\", \"bootstrapServer\":\"localhost:9092\"}");
        conditionData.setParamName("id");
        conditionData.setParamType("uri");
        conditionData.setParamValue("11");
        conditionData.setOperator("=");
        List<ConditionData> list = new ArrayList<>();
        list.add(conditionData);
        selectorData.setConditionList(list);
        pluginData.setEnabled(false);
        pluginData.setId(UUID.randomUUID().toString().replace("-", ""));
        pluginData.setConfig("{\"topic\":\"test\", \"bootstrapServer\":\"localhost:8082\"}");
    }

    @Test
    public void testHandlerPlugin() throws NoSuchFieldException, IllegalAccessException {
        loggingKafkaPluginDataHandler.handlerPlugin(pluginData);
        Field field = loggingKafkaPluginDataHandler.getClass().getDeclaredField("KAFKA_LOG_COLLECT_CLIENT");
        field.setAccessible(true);
        Assertions.assertEquals(field.get(loggingKafkaPluginDataHandler).getClass(), KafkaLogCollectClient.class);
    }

    @Test
    public void testHandlerSelector() {
        loggingKafkaPluginDataHandler.handlerSelector(selectorData);
        Assertions.assertNotEquals(AbstractLogPluginDataHandler.getSelectApiConfigMap().toString(), "{}");
    }

    @Test
    public void testSelectorWithoutTopicUsesTheTopicOfThePlugin() throws Exception {
        pluginData.setEnabled(true);
        selectorData.setHandle("{\"topic\":\"\", \"bootstrapServer\":\"localhost:9093\"}");
        try (MockedConstruction<KafkaProducer> construction = mockConstruction(KafkaProducer.class)) {
            loggingKafkaPluginDataHandler.handlerPlugin(pluginData);
            loggingKafkaPluginDataHandler.handlerSelector(selectorData);
            Assertions.assertEquals("test", topicOfTheNextLog(construction));

            pluginData.setConfig("{\"topic\":\"renamed\", \"bootstrapServer\":\"localhost:8082\"}");
            loggingKafkaPluginDataHandler.handlerPlugin(pluginData);
            Assertions.assertEquals("renamed", topicOfTheNextLog(construction));
        } finally {
            loggingKafkaPluginDataHandler.removeSelector(selectorData);
            pluginData.setEnabled(false);
            loggingKafkaPluginDataHandler.handlerPlugin(pluginData);
        }
    }

    @SuppressWarnings("unchecked")
    private String topicOfTheNextLog(final MockedConstruction<KafkaProducer> construction) throws Exception {
        ShenyuRequestLog log = new ShenyuRequestLog();
        log.setSelectorId(selectorData.getId());
        KafkaClientCache.getInstance().getKafkaClient(selectorData.getId()).consume(List.of(log));
        // the client of the selector is created after the one of the plugin
        KafkaProducer<String, String> producer = construction.constructed().get(construction.constructed().size() - 1);
        ArgumentCaptor<ProducerRecord<String, String>> sent = ArgumentCaptor.forClass(ProducerRecord.class);
        verify(producer).send(sent.capture(), any());
        return sent.getValue().topic();
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {"{}", "{\"topic\":\"test\", \"sampleRate\":\"1\"}"})
    public void testHandlerSelectorWithClearedHandleDropsSelectorOverride(final String clearedHandle) {
        // the selector gets a client of its own. Its producer is mocked, so the case does not wait for a broker.
        try (MockedConstruction<KafkaProducer> ignored = mockConstruction(KafkaProducer.class)) {
            loggingKafkaPluginDataHandler.handlerSelector(selectorData);
            Assertions.assertNotNull(AbstractLogPluginDataHandler.getSelectApiConfigMap().get(selectorData.getId()));

            selectorData.setHandle(clearedHandle);
            loggingKafkaPluginDataHandler.handlerSelector(selectorData);

            Assertions.assertNull(AbstractLogPluginDataHandler.getSelectApiConfigMap().get(selectorData.getId()));
            Assertions.assertNull(KafkaClientCache.getInstance().getKafkaClient(selectorData.getId()));
        }
    }

    @Test
    public void testHandlerSelectorWithClearedHandleKeepsAdmittedLogsDrainable() throws Exception {
        KafkaClientCache.getInstance().invalidateAll();
        AbstractLogPluginDataHandler.getSelectApiConfigMap().clear();
        try (MockedConstruction<KafkaProducer> construction = mockConstruction(KafkaProducer.class)) {
            // the selector gets a client of its own, so the collector keeps a queue per selector
            loggingKafkaPluginDataHandler.handlerSelector(selectorData);
            Assertions.assertEquals(1, construction.constructed().size());
        }
        LogCollector<ShenyuRequestLog> collector = KafkaLogCollector.getInstance();
        collector.start();
        try {
            ShenyuRequestLog requestLog = new ShenyuRequestLog();
            requestLog.setSelectorId(selectorData.getId());
            collector.collect(requestLog);
            Assertions.assertNotNull(selectorQueue(selectorData.getId()));

            selectorData.setHandle("");
            loggingKafkaPluginDataHandler.handlerSelector(selectorData);

            // the admitted log is still drained once the client of the last selector is gone
            Assertions.assertTrue(awaitDrained(selectorData.getId()));
        } finally {
            collector.close();
        }
    }

    private static boolean awaitDrained(final String selectorId) throws Exception {
        long deadline = System.currentTimeMillis() + DRAIN_TIMEOUT_MILLIS;
        while (System.currentTimeMillis() < deadline) {
            BlockingQueue<ShenyuRequestLog> queue = selectorQueue(selectorId);
            if (Objects.nonNull(queue) && queue.isEmpty()) {
                return true;
            }
            TimeUnit.MILLISECONDS.sleep(POLL_INTERVAL_MILLIS);
        }
        return false;
    }

    @SuppressWarnings("unchecked")
    private static BlockingQueue<ShenyuRequestLog> selectorQueue(final String selectorId) throws Exception {
        Field field = AbstractLogCollector.class.getDeclaredField("bufferQueueS");
        field.setAccessible(true);
        Map<String, BlockingQueue<ShenyuRequestLog>> bufferQueues =
                (Map<String, BlockingQueue<ShenyuRequestLog>>) field.get(KafkaLogCollector.getInstance());
        return bufferQueues.get(selectorId);
    }

    @Test
    public void testRemoveSelector() {
        loggingKafkaPluginDataHandler.handlerSelector(selectorData);
        Assertions.assertNotEquals(AbstractLogPluginDataHandler.getSelectApiConfigMap().toString(), "{}");
        loggingKafkaPluginDataHandler.removeSelector(selectorData);
        Assertions.assertEquals(AbstractLogPluginDataHandler.getSelectApiConfigMap().toString(), "{}");
    }

    @Test
    public void testPluginNamed() {
        Assertions.assertEquals(loggingKafkaPluginDataHandler.pluginNamed(), "loggingKafka");
    }

    @Test
    public void testGetKafkaLogCollectClient() {
        Assertions.assertEquals(LoggingKafkaPluginDataHandler.getKafkaLogCollectClient().getClass(), KafkaLogCollectClient.class);
    }

    @Test
    public void testGetSelectApiConfigMap() {
        Assertions.assertEquals(LoggingKafkaPluginDataHandler.getSelectApiConfigMap().getClass(), ConcurrentHashMap.class);
    }
}
