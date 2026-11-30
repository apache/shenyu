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

package org.apache.shenyu.springboot.starter.netty;

import io.netty.channel.ChannelOption;
import io.netty.channel.WriteBufferWaterMark;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.config.NettyHttpProperties;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.config.ssl.FileCertificateSource;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyFile;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.boot.web.embedded.netty.NettyReactiveWebServerFactory;
import org.springframework.boot.web.embedded.netty.NettyServerCustomizer;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import reactor.netty.http.server.HttpServer;
import reactor.netty.resources.LoopResources;
import reactor.netty.tcp.SslProvider;
import reactor.netty.tcp.TcpSslContextSpec;

import java.io.ByteArrayInputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.Function;

/**
 * The type shenyu netty web server factory.
 */
@Configuration
public class ShenyuNettyWebServerConfiguration {

    private static final Logger LOG = LoggerFactory.getLogger(ShenyuNettyWebServerConfiguration.class);

    private static final String MANUAL_MOD = "manual";

    private static final String K8S_MOD = "k8s";

    /**
     * Netty tcp config.
     *
     * @return the netty tcp config
     */
    @Bean
    @ConfigurationProperties(prefix = "shenyu.netty.http")
    public NettyHttpProperties nettyTcpProperties() {
        return new NettyHttpProperties();
    }

    /**
     * AsyncMapping for dynamic configure ssl.
     *
     * @return ShenyuSniAsyncMapping
     */
    @Bean
    @ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
    public ShenyuSniAsyncMapping shenyuSniAsyncMapping() {
        return new ShenyuSniAsyncMapping();
    }

    /**
     * Catalog of active gateway certificates for diagnostics and metrics.
     *
     * @return the certificate catalog
     */
    @Bean
    @ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
    public TlsCertificateCatalog tlsCertificateCatalog() {
        return new TlsCertificateCatalog();
    }

    /**
     * Shared certificate manager for startup activation and rotation.
     *
     * @param shenyuSniAsyncMapping the gateway SNI mapping
     * @param catalog the active certificate catalog
     * @return the certificate manager
     */
    @Bean
    @ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
    public TlsCertificateManager tlsCertificateManager(final ShenyuSniAsyncMapping shenyuSniAsyncMapping,
                                                       final TlsCertificateCatalog catalog) {
        return new TlsCertificateManager(shenyuSniAsyncMapping, catalog);
    }

    /**
     * Bounded reloader for manual certificate files.
     *
     * @param properties the properties
     * @param certificateManager the shared certificate manager
     * @return the file certificate reloader
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
    public FileCertificateReloader fileCertificateReloader(final ObjectProvider<NettyHttpProperties> properties,
                                                           final TlsCertificateManager certificateManager) {
        NettyHttpProperties nettyHttpProperties = Optional.ofNullable(properties.getIfAvailable()).orElse(new NettyHttpProperties());
        NettyHttpProperties.SniProperties sniProperties = nettyHttpProperties.getSni();
        List<FileCertificateSource> sources = new ArrayList<>();
        if (MANUAL_MOD.equals(sniProperties.getMod()) && CollectionUtils.isNotEmpty(sniProperties.getCertificates())) {
            for (SslCrtAndKeyFile certificate : sniProperties.getCertificates()) {
                sources.add(new FileCertificateSource(certificate.getDomain(), certificate.getKeyCertChainFile(), certificate.getKeyFile()));
            }
        }
        int intervalSeconds = Objects.isNull(sniProperties.getReloadIntervalSeconds()) ? 0 : sniProperties.getReloadIntervalSeconds();
        return new FileCertificateReloader(intervalSeconds, sources, certificateManager);
    }

    /**
     * Event loop resources owned by the application context, released when it closes.
     *
     * @param properties the properties
     * @return the loop resources
     */
    @Bean(destroyMethod = "dispose")
    @ConditionalOnProperty(value = "shenyu.netty.http.web-server-factory-enabled", havingValue = "true", matchIfMissing = true)
    public LoopResources shenyuServerLoopResources(final ObjectProvider<NettyHttpProperties> properties) {
        NettyHttpProperties nettyHttpProperties = Optional.ofNullable(properties.getIfAvailable()).orElse(new NettyHttpProperties());
        return LoopResources.create("shenyu-netty", nettyHttpProperties.getSelectCount(), nettyHttpProperties.getWorkerCount(), true);
    }

    /**
     * Netty reactive web server factory.
     *
     * @param properties the properties
     * @param shenyuSniAsyncMappingProvider shenyuSniAsyncMapping
     * @param tcpSslContextSpecs default tcpSslContextSpecs
     * @param tlsCertificateManagerProvider the shared certificate manager
     * @param loopResources the event loop resources
     * @return the netty reactive web server factory
     */
    @Bean
    @ConditionalOnProperty(value = "shenyu.netty.http.web-server-factory-enabled", havingValue = "true", matchIfMissing = true)
    public NettyReactiveWebServerFactory nettyReactiveWebServerFactory(final ObjectProvider<NettyHttpProperties> properties,
                                                                       final ObjectProvider<ShenyuSniAsyncMapping> shenyuSniAsyncMappingProvider,
                                                                       final ObjectProvider<TcpSslContextSpec> tcpSslContextSpecs,
                                                                       final ObjectProvider<TlsCertificateManager> tlsCertificateManagerProvider,
                                                                       final LoopResources loopResources) {
        NettyHttpProperties nettyHttpProperties = Optional.ofNullable(properties.getIfAvailable()).orElse(new NettyHttpProperties());
        NettyReactiveWebServerFactory webServerFactory = new ShenyuNettyReactiveWebServerFactory(nettyHttpProperties);
        webServerFactory.addServerCustomizers(new EventLoopNettyCustomizer(nettyHttpProperties, loopResources, httpServer -> {
            HttpServer server = httpServer;
            // Configure sni certificates
            NettyHttpProperties.SniProperties sniProperties = nettyHttpProperties.getSni();
            if (sniProperties.getEnabled()) {
                ShenyuSniAsyncMapping shenyuSniAsyncMapping = shenyuSniAsyncMappingProvider.getIfAvailable();
                if (Objects.isNull(shenyuSniAsyncMapping)) {
                    throw new ShenyuException("Can not find shenyuSniAsyncMapping bean");
                }
                if (MANUAL_MOD.equals(sniProperties.getMod())) {
                    List<SslCrtAndKeyFile> certificates = sniProperties.getCertificates();
                    if (CollectionUtils.isEmpty(certificates)) {
                        throw new ShenyuException("At least one certificate is required");
                    }
                    TlsCertificateManager certificateManager = tlsCertificateManagerProvider.getIfAvailable();
                    if (Objects.isNull(certificateManager)) {
                        throw new ShenyuException("Can not find tlsCertificateManager bean");
                    }
                    // The first configured certificate is the server default, so an unusable one fails startup.
                    ValidatedCertificate defaultCertificate = certificateManager.validateOrFail(certificates.get(0));
                    certificateManager.activate(defaultCertificate);
                    for (SslCrtAndKeyFile certificate : certificates.subList(1, certificates.size())) {
                        try {
                            certificateManager.activate(certificateManager.validate(certificate));
                        } catch (RuntimeException e) {
                            LOG.error("Ignore an unusable TLS certificate for domain {}: {}", certificate.getDomain(), e.getMessage());
                        }
                    }

                    TcpSslContextSpec defaultSpec = TcpSslContextSpec.forServer(
                            new ByteArrayInputStream(defaultCertificate.getCertificateChain()),
                            new ByteArrayInputStream(defaultCertificate.getPrivateKey()));

                    server = server.secure(spec -> spec.sslContext(defaultSpec)
                                .setSniAsyncMappings(shenyuSniAsyncMapping), false);
                } else if (K8S_MOD.equals(sniProperties.getMod())) {
                    TcpSslContextSpec defaultSpec = Objects.requireNonNull(tcpSslContextSpecs.getIfAvailable());
                    server = server.secure(spec -> spec.sslContext(defaultSpec)
                            .setSniAsyncMappings(shenyuSniAsyncMapping), false);
                    shenyuSniAsyncMapping.addSslProvider("shenyu-default", SslProvider.builder().sslContext(defaultSpec).build());
                } else {
                    throw new ShenyuException("Cannot read the sni mod");
                }
            }
            return server;
        }));
        return webServerFactory;
    }

    private static class EventLoopNettyCustomizer implements NettyServerCustomizer {

        private final NettyHttpProperties nettyHttpProperties;

        private final LoopResources loopResources;

        private final Function<HttpServer, HttpServer> sniProcessor;
    
        /**
         * Instantiates a new Event loop netty customizer.
         *
         * @param nettyHttpProperties the netty tcp config
         * @param loopResources the event loop resources
         * @param sniProcessor the sni processor
         */
        EventLoopNettyCustomizer(final NettyHttpProperties nettyHttpProperties,
                                 final LoopResources loopResources,
                                 final Function<HttpServer, HttpServer> sniProcessor) {
            this.nettyHttpProperties = nettyHttpProperties;
            this.loopResources = loopResources;
            this.sniProcessor = sniProcessor;
        }

        @Override
        public HttpServer apply(final HttpServer httpServer) {
            return sniProcessor.apply(httpServer)
                    .runOn(loopResources)
                    .accessLog(nettyHttpProperties.getAccessLog())
                    // configure http request decoder
                    .httpRequestDecoder(spec -> {
                        NettyHttpProperties.HttpDecoderProperties decoder = nettyHttpProperties.getHttpDecoder();
                        if (Objects.nonNull(decoder)) {
                            spec.maxInitialLineLength(decoder.getMaxInitialLineLength());
                            spec.maxHeaderSize(decoder.getMaxHeaderSize());
                            spec.maxChunkSize(decoder.getMaxChunkSize());
                        }
                        return spec;
                    })
                    // server socket channel parameters
                    .option(ChannelOption.SO_BACKLOG, nettyHttpProperties.getServerSocketChannel().getSoBacklog())
                    .option(ChannelOption.SO_REUSEADDR, nettyHttpProperties.getServerSocketChannel().isSoReuseAddr())
                    // common parameters
                    .option(ChannelOption.CONNECT_TIMEOUT_MILLIS, nettyHttpProperties.getServerSocketChannel().getConnectTimeoutMillis())
                    .option(ChannelOption.WRITE_BUFFER_WATER_MARK, new WriteBufferWaterMark(nettyHttpProperties.getServerSocketChannel().getWriteBufferLowWaterMark(),
                            nettyHttpProperties.getServerSocketChannel().getWriteBufferHighWaterMark()))
                    .option(ChannelOption.WRITE_SPIN_COUNT, nettyHttpProperties.getServerSocketChannel().getWriteSpinCount())
                    .option(ChannelOption.AUTO_READ, nettyHttpProperties.getServerSocketChannel().isAutoRead())
                    .option(ChannelOption.ALLOCATOR, nettyHttpProperties.getServerSocketChannel().getAllocator())
                    .option(ChannelOption.MESSAGE_SIZE_ESTIMATOR, nettyHttpProperties.getServerSocketChannel().getMessageSizeEstimatorBuild())
                    .option(ChannelOption.SINGLE_EVENTEXECUTOR_PER_GROUP, nettyHttpProperties.getServerSocketChannel().getSingleEventExecutorPerGroup())

                    // socket channel parameters
                    .childOption(ChannelOption.SO_KEEPALIVE, nettyHttpProperties.getSocketChannel().isSoKeepAlive())
                    .childOption(ChannelOption.SO_LINGER, nettyHttpProperties.getSocketChannel().getSoLinger())
                    .childOption(ChannelOption.TCP_NODELAY, nettyHttpProperties.getSocketChannel().isTcpNoDelay())
                    .childOption(ChannelOption.IP_TOS, nettyHttpProperties.getSocketChannel().getIpTos())
                    .childOption(ChannelOption.ALLOW_HALF_CLOSURE, nettyHttpProperties.getSocketChannel().isAllowHalfClosure())
                    .childOption(ChannelOption.SO_REUSEADDR, nettyHttpProperties.getSocketChannel().isSoReuseAddr())
                    // common parameters
                    .childOption(ChannelOption.CONNECT_TIMEOUT_MILLIS, nettyHttpProperties.getSocketChannel().getConnectTimeoutMillis())
                    .childOption(ChannelOption.WRITE_BUFFER_WATER_MARK, new WriteBufferWaterMark(nettyHttpProperties.getSocketChannel().getWriteBufferLowWaterMark(),
                    nettyHttpProperties.getSocketChannel().getWriteBufferHighWaterMark()))
                    .childOption(ChannelOption.WRITE_SPIN_COUNT, nettyHttpProperties.getSocketChannel().getWriteSpinCount())
                    .childOption(ChannelOption.AUTO_READ, nettyHttpProperties.getSocketChannel().isAutoRead())
                    .childOption(ChannelOption.ALLOCATOR, nettyHttpProperties.getSocketChannel().getAllocator())
                    .childOption(ChannelOption.MESSAGE_SIZE_ESTIMATOR, nettyHttpProperties.getSocketChannel().getMessageSizeEstimatorBuild())
                    .childOption(ChannelOption.SINGLE_EVENTEXECUTOR_PER_GROUP, nettyHttpProperties.getSocketChannel().getSingleEventExecutorPerGroup());
        }
    }
}
