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

package org.apache.shenyu.plugin.logging.rocketmq.client;

import org.apache.rocketmq.common.protocol.RequestCode;
import org.apache.rocketmq.remoting.exception.RemotingCommandException;
import org.apache.rocketmq.remoting.protocol.RemotingCommand;
import org.apache.rocketmq.remoting.protocol.SerializeType;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.InputStream;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Compatibility checks for RocketMQ's use of the Fastjson 1 API.
 */
class RocketMQRemotingCompatibilityTest {

    @Test
    void remotingUsesTheFastjsonCompatibilityModuleMatchingFastjson2() throws IOException {
        String compatibilityVersion = artifactVersion("com.alibaba/fastjson");
        assertTrue(compatibilityVersion.startsWith("2."), () -> "RocketMQ resolved fastjson " + compatibilityVersion);
        assertEquals(artifactVersion("com.alibaba.fastjson2/fastjson2"), compatibilityVersion);
    }

    @Test
    void jsonCommandRoundTripsThroughRocketMqRemoting() throws RemotingCommandException {
        RemotingCommand command = RemotingCommand.createRequestCommand(RequestCode.SEND_MESSAGE, null);
        command.setSerializeTypeCurrentRPC(SerializeType.JSON);
        command.setRemark("网关日志");
        command.addExtField("topic", "shenyu-log");
        command.setBody("hello".getBytes(StandardCharsets.UTF_8));

        ByteBuffer frame = command.encode();
        // The transport consumes the frame length before handing the payload to the decoder.
        int length = frame.getInt();
        assertEquals(length, frame.remaining());
        RemotingCommand decoded = RemotingCommand.decode(frame.slice());
        assertEquals(command.getCode(), decoded.getCode());
        assertEquals(command.getRemark(), decoded.getRemark());
        assertEquals(command.getExtFields(), decoded.getExtFields());
        assertArrayEquals(command.getBody(), decoded.getBody());
    }

    private String artifactVersion(final String coordinate) throws IOException {
        String path = "/META-INF/maven/" + coordinate + "/pom.properties";
        try (InputStream input = getClass().getResourceAsStream(path)) {
            assertNotNull(input, path);
            Properties properties = new Properties();
            properties.load(input);
            String version = properties.getProperty("version");
            assertNotNull(version, path);
            return version;
        }
    }
}
