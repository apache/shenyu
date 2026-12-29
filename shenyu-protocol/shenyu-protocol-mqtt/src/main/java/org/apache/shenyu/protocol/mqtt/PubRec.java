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

package org.apache.shenyu.protocol.mqtt;

import io.netty.channel.ChannelHandlerContext;
import io.netty.handler.codec.mqtt.MqttFixedHeader;
import io.netty.handler.codec.mqtt.MqttMessage;
import io.netty.handler.codec.mqtt.MqttMessageIdVariableHeader;
import io.netty.handler.codec.mqtt.MqttQoS;

import static io.netty.channel.ChannelFutureListener.FIRE_EXCEPTION_ON_FAILURE;
import static io.netty.handler.codec.mqtt.MqttMessageType.PUBREL;

/**
 * Publish received. A subscriber answers a QoS 2 message with it and may keep the message back until the PUBREL.
 */
public class PubRec extends MessageType {

    @Override
    public void pubRec(final ChannelHandlerContext ctx, final MqttMessage msg) {
        if (!isConnected(ctx.channel())) {
            ctx.channel().close().addListener(FIRE_EXCEPTION_ON_FAILURE);
            return;
        }
        MqttMessageIdVariableHeader received = (MqttMessageIdVariableHeader) msg.variableHeader();
        // the protocol reserves the flags 0010 for a PUBREL, which is the QoS 1 of the header
        MqttFixedHeader fixedHeader = new MqttFixedHeader(PUBREL, false, MqttQoS.AT_LEAST_ONCE, false, 0);
        ctx.writeAndFlush(new MqttMessage(fixedHeader, MqttMessageIdVariableHeader.from(received.messageId())));
    }
}
