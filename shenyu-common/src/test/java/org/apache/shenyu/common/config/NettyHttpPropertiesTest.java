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

package org.apache.shenyu.common.config;

import io.netty.buffer.PooledByteBufAllocator;
import io.netty.buffer.UnpooledByteBufAllocator;
import io.netty.channel.DefaultMessageSizeEstimator;
import io.netty.channel.MessageSizeEstimator;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyFile;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link NettyHttpProperties} and {@link NettyChannelProperties}.
 */
final class NettyHttpPropertiesTest {

    @Test
    void testNettyChannelPropertiesAllocatorAndEstimator() {
        NettyChannelProperties channel = new NettyChannelProperties();
        assertEquals(10000, channel.getConnectTimeoutMillis());
        assertEquals(65536, channel.getWriteBufferHighWaterMark());
        assertEquals(32768, channel.getWriteBufferLowWaterMark());
        assertEquals(16, channel.getWriteSpinCount());
        assertFalse(channel.isAutoRead());
        assertEquals("pooled", channel.getAllocType());
        assertSame(PooledByteBufAllocator.DEFAULT, channel.getAllocator());
        assertFalse(channel.isSoReuseAddr());
        assertEquals(8, channel.getMessageSizeEstimator());
        assertSame(DefaultMessageSizeEstimator.DEFAULT, channel.getMessageSizeEstimatorBuild());
        assertTrue(channel.getSingleEventExecutorPerGroup());

        channel.setAllocType("unpooled");
        assertSame(UnpooledByteBufAllocator.DEFAULT, channel.getAllocator());

        channel.setAllocType(null);
        assertSame(PooledByteBufAllocator.DEFAULT, channel.getAllocator());

        channel.setMessageSizeEstimator(null);
        assertSame(DefaultMessageSizeEstimator.DEFAULT, channel.getMessageSizeEstimatorBuild());

        channel.setMessageSizeEstimator(64);
        MessageSizeEstimator customEstimator = channel.getMessageSizeEstimatorBuild();
        assertNotNull(customEstimator);
        assertNotSame(DefaultMessageSizeEstimator.DEFAULT, customEstimator);
        assertEquals(64, customEstimator.newHandle().size(new Object()));

        channel.setMessageSizeEstimator(-1);
        assertThrows(IllegalArgumentException.class, channel::getMessageSizeEstimatorBuild);

        channel.setConnectTimeoutMillis(5000);
        channel.setWriteBufferHighWaterMark(131072);
        channel.setWriteBufferLowWaterMark(65536);
        channel.setWriteSpinCount(32);
        channel.setAutoRead(true);
        channel.setSoReuseAddr(true);
        channel.setSingleEventExecutorPerGroup(false);

        assertEquals(5000, channel.getConnectTimeoutMillis());
        assertEquals(131072, channel.getWriteBufferHighWaterMark());
        assertEquals(65536, channel.getWriteBufferLowWaterMark());
        assertEquals(32, channel.getWriteSpinCount());
        assertTrue(channel.isAutoRead());
        assertTrue(channel.isSoReuseAddr());
        assertFalse(channel.getSingleEventExecutorPerGroup());
    }

    @Test
    void testNettyHttpPropertiesDefaultsAndNestedSections() {
        NettyHttpProperties props = new NettyHttpProperties();
        assertTrue(props.isWebServerFactoryEnabled());
        assertEquals(1, props.getSelectCount());
        assertTrue(props.getWorkerCount() >= 2);
        assertFalse(props.getAccessLog());
        assertNull(props.getAdditionalHttpPort());

        props.setWebServerFactoryEnabled(false);
        props.setSelectCount(2);
        props.setWorkerCount(8);
        props.setAccessLog(true);
        props.setAdditionalHttpPort(8080);

        assertFalse(props.isWebServerFactoryEnabled());
        assertEquals(2, props.getSelectCount());
        assertEquals(8, props.getWorkerCount());
        assertTrue(props.getAccessLog());
        assertEquals(8080, props.getAdditionalHttpPort());

        NettyHttpProperties.ServerSocketChannelProperties serverChannel = new NettyHttpProperties.ServerSocketChannelProperties();
        assertEquals(128, serverChannel.getSoBacklog());
        serverChannel.setSoBacklog(512);
        props.setServerSocketChannel(serverChannel);
        assertEquals(512, props.getServerSocketChannel().getSoBacklog());

        NettyHttpProperties.SocketChannelProperties socketChannel = new NettyHttpProperties.SocketChannelProperties();
        assertFalse(socketChannel.isSoKeepAlive());
        assertEquals(-1, socketChannel.getSoLinger());
        assertTrue(socketChannel.isTcpNoDelay());
        assertEquals(0, socketChannel.getIpTos());
        assertFalse(socketChannel.isAllowHalfClosure());
        socketChannel.setSoKeepAlive(true);
        socketChannel.setSoLinger(5);
        socketChannel.setTcpNoDelay(false);
        socketChannel.setIpTos(16);
        socketChannel.setAllowHalfClosure(true);
        props.setSocketChannel(socketChannel);
        assertTrue(props.getSocketChannel().isSoKeepAlive());
        assertEquals(5, props.getSocketChannel().getSoLinger());
        assertFalse(props.getSocketChannel().isTcpNoDelay());
        assertEquals(16, props.getSocketChannel().getIpTos());
        assertTrue(props.getSocketChannel().isAllowHalfClosure());

        NettyHttpProperties.HttpDecoderProperties decoder = new NettyHttpProperties.HttpDecoderProperties();
        assertEquals(4096, decoder.getMaxInitialLineLength());
        assertEquals(8192, decoder.getMaxHeaderSize());
        assertEquals(8192, decoder.getMaxChunkSize());
        decoder.setMaxInitialLineLength(8192);
        decoder.setMaxHeaderSize(16384);
        decoder.setMaxChunkSize(32768);
        props.setHttpDecoder(decoder);
        assertEquals(8192, props.getHttpDecoder().getMaxInitialLineLength());
        assertEquals(16384, props.getHttpDecoder().getMaxHeaderSize());
        assertEquals(32768, props.getHttpDecoder().getMaxChunkSize());

        NettyHttpProperties.SniProperties sni = new NettyHttpProperties.SniProperties();
        assertFalse(sni.getEnabled());
        assertEquals(0, sni.getReloadIntervalSeconds());
        SslCrtAndKeyFile cert = new SslCrtAndKeyFile("example.com", "/tmp/c.pem", "/tmp/k.pem");
        sni.setEnabled(true);
        sni.setMod("k8s");
        sni.setDefaultK8sSecretNamespace("shenyu-system");
        sni.setDefaultK8sSecretName("gateway-tls");
        sni.setCertificates(List.of(cert));
        sni.setReloadIntervalSeconds(60);
        props.setSni(sni);
        assertTrue(props.getSni().getEnabled());
        assertEquals("k8s", props.getSni().getMod());
        assertEquals("shenyu-system", props.getSni().getDefaultK8sSecretNamespace());
        assertEquals("gateway-tls", props.getSni().getDefaultK8sSecretName());
        assertEquals(1, props.getSni().getCertificates().size());
        assertEquals(60, props.getSni().getReloadIntervalSeconds());
    }
}
