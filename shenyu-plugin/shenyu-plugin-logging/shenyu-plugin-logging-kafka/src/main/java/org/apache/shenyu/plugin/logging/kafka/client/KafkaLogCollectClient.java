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

import net.jpountz.lz4.LZ4Compressor;
import net.jpountz.lz4.LZ4Factory;
import org.apache.commons.lang3.StringUtils;
import org.apache.kafka.clients.CommonClientConfigs;
import org.apache.kafka.clients.producer.KafkaProducer;
import org.apache.kafka.clients.producer.ProducerConfig;
import org.apache.kafka.clients.producer.ProducerRecord;
import org.apache.kafka.common.KafkaException;
import org.apache.kafka.common.config.SaslConfigs;
import org.apache.kafka.common.serialization.StringSerializer;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.plugin.logging.common.client.AbstractLogConsumeClient;
import org.apache.shenyu.plugin.logging.common.entity.LZ4CompressData;
import org.apache.shenyu.plugin.logging.common.entity.ShenyuRequestLog;
import org.apache.shenyu.plugin.logging.kafka.config.KafkaLogCollectConfig;
import org.apache.shenyu.plugin.logging.kafka.handler.LoggingKafkaPluginDataHandler;
import org.springframework.lang.NonNull;

import java.nio.charset.StandardCharsets;
import java.text.MessageFormat;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Properties;

/**
 * queue-based logging collector.
 */
public class KafkaLogCollectClient extends AbstractLogConsumeClient<KafkaLogCollectConfig.KafkaLogConfig, ShenyuRequestLog> {

    private static final long RECONNECT_INTERVAL_MILLIS = 30_000L;

    private static Map<String, String> apiTopicMap = new HashMap<>();

    private final long reconnectIntervalMillis;

    private volatile Thread reconnectThread;

    private KafkaProducer<String, String> producer;

    private String topic;

    public KafkaLogCollectClient() {
        this(RECONNECT_INTERVAL_MILLIS);
    }

    KafkaLogCollectClient(final long reconnectIntervalMillis) {
        this.reconnectIntervalMillis = reconnectIntervalMillis;
    }

    @Override
    public void initClient(final KafkaLogCollectConfig.KafkaLogConfig config) {
        // a running attempt holds the lock and can block for max.block.ms, so interrupt it first
        stopReconnect();
        synchronized (this) {
            // the call this one waited for may have started another retry
            stopReconnect();
            super.initClient(config);
        }
    }

    @Override
    public void close() {
        stopReconnect();
        synchronized (this) {
            stopReconnect();
            super.close();
        }
    }

    /**
     * init producer.
     *
     * @param config kafka props
     * @return true if the client was initialized successfully
     */
    @Override
    public boolean initClient0(@NonNull final KafkaLogCollectConfig.KafkaLogConfig config) {
        if (StringUtils.isBlank(config.getBootstrapServer()) || StringUtils.isBlank(config.getTopic())) {
            LOG.error("kafka props is empty. failed init kafka producer");
            return false;
        }

        LOG.info("init kafka log client, topic: {}, bootstrapServer: {}", config.getTopic(), config.getBootstrapServer());

        String topic = config.getTopic();
        String nameserverAddress = config.getBootstrapServer();

        if (StringUtils.isBlank(topic) || StringUtils.isBlank(nameserverAddress)) {
            LOG.error("init kafkaLogCollectClient error, please check topic or nameserverAddress");
            return false;
        }
        this.topic = topic;

        Properties props = new Properties();
        props.put(ProducerConfig.KEY_SERIALIZER_CLASS_CONFIG, StringSerializer.class.getName());
        props.put(ProducerConfig.VALUE_SERIALIZER_CLASS_CONFIG, StringSerializer.class.getName());
        props.put(CommonClientConfigs.BOOTSTRAP_SERVERS_CONFIG, config.getBootstrapServer());
        if (!StringUtils.isBlank(config.getSecurityProtocol())
                && !StringUtils.isBlank(config.getSaslMechanism())) {
            props.put(CommonClientConfigs.SECURITY_PROTOCOL_CONFIG, config.getSecurityProtocol());
            props.put(SaslConfigs.SASL_MECHANISM, config.getSaslMechanism());
            props.put(SaslConfigs.SASL_JAAS_CONFIG,
                    MessageFormat
                            .format("org.apache.kafka.common.security.scram.ScramLoginModule required username=\"{0}\" password=\"{1}\";",
                                    config.getUserName(), config.getPassWord()));
        }
        try {
            connect(props);
            return true;
        } catch (KafkaException e) {
            LOG.error("Failed to initialize kafka producer, access logs are dropped until a retry succeeds", e);
            startReconnect(props);
            return false;
        }
    }

    private void connect(final Properties props) {
        try {
            producer = createProducer(props);
            producer.partitionsFor(this.topic);
            LOG.info("kafka topic metadata fetched successfully");
        } catch (RuntimeException e) {
            closeFailedProducer();
            throw e;
        }
    }

    KafkaProducer<String, String> createProducer(final Properties props) {
        return new KafkaProducer<>(props);
    }

    private void closeFailedProducer() {
        if (Objects.isNull(producer)) {
            return;
        }
        try {
            producer.close();
        } catch (KafkaException e) {
            // an interrupted attempt closes the producer too, and close() reports the interrupt
            LOG.warn("kafka producer close error: {}", e.getMessage());
        } finally {
            producer = null;
        }
    }

    private void startReconnect(final Properties props) {
        Thread thread = ShenyuThreadFactory.create("kafka-log-reconnect", true).newThread(() -> reconnect(props));
        // stopReconnect can clear the field at any time
        reconnectThread = thread;
        thread.start();
    }

    private void stopReconnect() {
        Thread thread = reconnectThread;
        reconnectThread = null;
        if (Objects.nonNull(thread)) {
            thread.interrupt();
        }
    }

    private void reconnect(final Properties props) {
        try {
            do {
                Thread.sleep(reconnectIntervalMillis);
            } while (!tryReconnect(props));
        } catch (InterruptedException e) {
            LOG.debug("kafka log client stops reconnecting");
        }
    }

    private synchronized boolean tryReconnect(final Properties props) {
        if (reconnectThread != Thread.currentThread()) {
            return true;
        }
        try {
            connect(props);
            reconnectThread = null;
            markStarted();
            return true;
        } catch (KafkaException e) {
            LOG.warn("kafka is still unavailable, access logs are dropped: {}", e.getMessage());
            return false;
        } catch (RuntimeException e) {
            LOG.error("Failed to reconnect kafka, access logs are dropped until the configuration changes", e);
            reconnectThread = null;
            super.close();
            return true;
        }
    }

    /**
     * store logs.
     *
     * @param logs list of log
     */
    @Override
    public void consume0(@NonNull final List<ShenyuRequestLog> logs) {
        // close0 clears the field, possibly while this batch is being sent
        KafkaProducer<String, String> currentProducer = producer;
        if (Objects.isNull(currentProducer)) {
            LOG.warn("Kafka producer is not initialized.");
            return;
        }
        logs.forEach(log -> {
            String logTopic = Optional.ofNullable(LoggingKafkaPluginDataHandler.getSelectApiConfigMap().get(log.getSelectorId()))
                    .map(apiConfig -> StringUtils.defaultIfBlank(apiConfig.getTopic(), topic)
                    ).orElse(topic);
            try {
                LOG.info("logTopic:{}, log:{}", logTopic, log);
                currentProducer.send(toProducerRecord(logTopic, log), (metadata, exception) -> {
                    LOG.info("kafka push logs metadata:{}", GsonUtils.getInstance().toJson(metadata));
                    if (Objects.nonNull(exception)) {
                        LOG.error("kafka push logs error", exception);
                    }
                });
            } catch (Exception e) {
                LOG.error("kafka push logs error", e);
            }
        });
        try {
            currentProducer.flush();
        } catch (Exception e) {
            LOG.error("kafka flush logs error", e);
        }
    }

    private ProducerRecord<String, String> toProducerRecord(final String logTopic, final ShenyuRequestLog log) {
        String compressAlg = StringUtils.defaultIfBlank(KafkaLogCollectConfig.INSTANCE.getKafkaLogConfig().getCompressAlg(), "");
        if ("LZ4".equalsIgnoreCase(compressAlg.trim())) {
            byte[] bytes = JsonUtils.toJson(log).getBytes(StandardCharsets.UTF_8);
            LZ4CompressData lz4CompressData = new LZ4CompressData(bytes.length, compressedByte(bytes));
            return new ProducerRecord<>(logTopic, JsonUtils.toJson(lz4CompressData));
        }
        String json = JsonUtils.toJson(log);
        // Preserve the second attempt if a deferred header failed during serialization.
        if (Constants.EMPTY_JSON.equals(json)) {
            json = JsonUtils.toJson(log);
        }
        return new ProducerRecord<>(logTopic, json);
    }

    private byte[] compressedByte(final byte[] srcByte) {
        LZ4Factory factory = LZ4Factory.fastestInstance();
        LZ4Compressor compressor = factory.fastCompressor();
        return compressor.compress(srcByte);
    }

    /**
     * set api topic map.
     *
     * @param uriTopicMap api topic map
     */
    public static void setTopic(final Map<String, String> uriTopicMap) {
        apiTopicMap = uriTopicMap;
    }

    /**
     * close producer.
     */
    @Override
    public void close0() {
        if (Objects.nonNull(producer)) {
            try {
                producer.close();
            } finally {
                producer = null;
            }
        }
    }
}
