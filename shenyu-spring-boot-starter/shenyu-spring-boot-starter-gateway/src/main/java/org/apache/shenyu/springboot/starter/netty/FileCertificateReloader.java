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

import org.apache.shenyu.common.config.ssl.FileCertificateSource;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Objects;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

/**
 * Re-reads manual certificate files on a bounded schedule and activates changed revisions.
 *
 * <p>One daemon thread per gateway polls the configured files; unchanged files are skipped by
 * comparing content revisions. A failed read or validation keeps the serving certificate and is
 * recorded on the catalog entry. A non-positive interval disables polling and preserves the
 * load-once behavior.</p>
 */
public final class FileCertificateReloader implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(FileCertificateReloader.class);

    private static final String THREAD_NAME = "shenyu-tls-certificate-reload";

    private final List<FileCertificateSource> sources;

    private final TlsCertificateManager certificateManager;

    private final ScheduledExecutorService executor;

    /**
     * Instantiates a new file certificate reloader.
     *
     * @param intervalSeconds the polling interval in seconds, zero or negative disables polling
     * @param sources the configured file sources
     * @param certificateManager the shared certificate manager
     */
    public FileCertificateReloader(final int intervalSeconds, final List<FileCertificateSource> sources,
                                   final TlsCertificateManager certificateManager) {
        this.sources = List.copyOf(sources);
        this.certificateManager = Objects.requireNonNull(certificateManager);
        if (intervalSeconds <= 0 || this.sources.isEmpty()) {
            this.executor = null;
            return;
        }
        this.executor = Executors.newSingleThreadScheduledExecutor(runnable -> {
            Thread thread = new Thread(runnable, THREAD_NAME);
            thread.setDaemon(true);
            return thread;
        });
        this.executor.scheduleWithFixedDelay(this::reload, intervalSeconds, intervalSeconds, TimeUnit.SECONDS);
    }

    void reload() {
        for (FileCertificateSource source : sources) {
            try {
                if (certificateManager.refresh(source.getDomain(), source)) {
                    LOG.info("Rotated TLS certificate for domain {} from {}", source.getDomain(), source.id());
                }
            } catch (RuntimeException e) {
                LOG.warn("Keep the active TLS certificate for domain {}: {}", source.getDomain(), e.getMessage());
            }
        }
    }

    @Override
    public void close() {
        if (Objects.nonNull(executor)) {
            executor.shutdownNow();
        }
    }
}
