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

package org.apache.shenyu.admin.service.register;

import com.google.common.collect.Interner;
import com.google.common.collect.Interners;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.collections4.ListUtils;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingException;
import org.apache.shenyu.common.timer.AbstractRetryTask;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.TimerTask;
import org.apache.shenyu.common.timer.WheelTimerFactory;
import org.apache.shenyu.common.utils.PluginNameAdapter;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * FallbackShenyuClientRegisterService .
 */
public abstract class FallbackShenyuClientRegisterService implements ShenyuClientRegisterService {

    private static final Logger LOG = LoggerFactory.getLogger(FallbackShenyuClientRegisterService.class);

    private final Map<String, FallbackHolder> fallsRegisters = new ConcurrentHashMap<>();

    private final Interner<String> keyLocks = Interners.newWeakInterner();

    private final Timer timer;

    /**
     * Instantiates a new Fallback shenyu client register service.
     */
    protected FallbackShenyuClientRegisterService() {
        this(WheelTimerFactory.getSharedTimer());
    }

    /**
     * Instantiates a new Fallback shenyu client register service that schedules its retries on the given timer.
     *
     * @param timer the timer of the retries
     */
    protected FallbackShenyuClientRegisterService(final Timer timer) {
        this.timer = timer;
    }

    /**
     * Register uri string.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @return the string
     */
    @Override
    public String registerURI(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        String result;
        String key = key(selectorName, namespaceId);
        // Registrations and retries of a key run one at a time, so a retry never writes over a newer registration.
        synchronized (keyLocks.intern(key)) {
            try {
                result = this.doRegisterURI(selectorName, uriList, namespaceId);
                // Only these addresses are done; a pending retry of another instance of the selector stays queued.
                this.removeRegistered(key, uriList);
                LOG.info("Register success: {},{},{}", namespaceId, selectorName, uriList);
            } catch (Exception ex) {
                if (ex instanceof RegistrationFencingException) {
                    throw (RegistrationFencingException) ex;
                }
                LOG.error("Register exception: cause: {}", ex.getMessage());
                result = "";
                this.addFallback(key, new FallbackHolder(selectorName, uriList, namespaceId));
            }
        }
        return result;
    }

    /**
     * Cancels the pending retry of the given addresses, so that a retry does not register an instance again after it went offline.
     * It waits for a retry of the selector that is running, so call it before the offline transaction starts.
     *
     * @param selectorName the selector name
     * @param uriList      the addresses that go offline
     * @param namespaceId  the namespace id
     */
    protected final void cancelPendingRegistration(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        String key = key(selectorName, namespaceId);
        synchronized (keyLocks.intern(key)) {
            this.removeRegistered(key, uriList);
        }
    }
    
    @Override
    public String heartbeat(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        return doHeartbeat(selectorName, uriList, namespaceId);
    }

    @Override
    public String draining(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        return doDraining(selectorName, uriList, namespaceId);
    }

    @Override
    public String notReady(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        return doNotReady(selectorName, uriList, namespaceId);
    }

    @Override
    public String ready(final String selectorName, final List<URIRegisterDTO> uriList, final String namespaceId) {
        return doReady(selectorName, uriList, namespaceId);
    }
    
    private void addFallback(final String key, final FallbackHolder holder) {
        final AtomicBoolean created = new AtomicBoolean();
        final FallbackHolder pending = fallsRegisters.compute(key, (k, old) -> {
            if (Objects.isNull(old)) {
                created.set(true);
                return holder;
            }
            // The scheduled retry of this key registers the merged list.
            return old.merge(holder.uriList());
        });
        if (created.get()) {
            timer.add(new FallbackRegisterTask(key, this));
        }
        LOG.info("Add to Fallback and wait for execution, {}:{}:{}", pending.namespaceId(), pending.selectorName(), pending.uriList());
    }

    /**
     * Removes registered addresses from the pending retry of the key.
     *
     * @param key        the fallback key
     * @param registered the registrations that are done
     * @return the retry still pending, or null when nothing is left
     */
    private FallbackHolder removeRegistered(final String key, final List<URIRegisterDTO> registered) {
        if (CollectionUtils.isEmpty(registered)) {
            return fallsRegisters.get(key);
        }
        return fallsRegisters.computeIfPresent(key, (k, pending) -> pending.without(registered));
    }

    private void recover(final String key) {
        synchronized (keyLocks.intern(key)) {
            recoverPending(key);
        }
    }

    private void recoverPending(final String key) {
        FallbackHolder fallbackHolder = fallsRegisters.get(key);
        if (Objects.isNull(fallbackHolder)) {
            return;
        }
        if (CollectionUtils.isEmpty(fallbackHolder.uriList())) {
            // nothing to register: drop the entry instead of scheduling it again
            fallsRegisters.remove(key);
            return;
        }
        List<URIRegisterDTO> uriList = fallbackHolder.uriList();
        String selectorName = fallbackHolder.selectorName();
        List<URIRegisterDTO> done = uriList;
        try {
            this.doRegisterURI(selectorName, uriList, fallbackHolder.namespaceId());
            LOG.info("Register success: {},{}", selectorName, uriList);
        } catch (RegistrationFencingException ex) {
            // A protected target never accepts a queued legacy registration; drop it instead of retrying.
            LOG.warn("Discard fenced fallback registration {}:{}: {}", fallbackHolder.namespaceId(),
                    selectorName, ex.getMessage());
            if (uriList.size() > 1) {
                // One fenced address rejects the whole list, which may hold other instances.
                done = this.recoverOneByOne(fallbackHolder);
            }
        }
        // What is left failed again and needs another retry. A registration of this key waits for the key lock,
        // so nothing is merged in while this retry runs.
        if (Objects.nonNull(this.removeRegistered(key, done))) {
            timer.add(new FallbackRegisterTask(key, this));
        }
    }

    private List<URIRegisterDTO> recoverOneByOne(final FallbackHolder fallbackHolder) {
        List<URIRegisterDTO> done = new ArrayList<>();
        for (URIRegisterDTO uri : fallbackHolder.uriList()) {
            try {
                this.doRegisterURI(fallbackHolder.selectorName(), Collections.singletonList(uri), fallbackHolder.namespaceId());
                done.add(uri);
            } catch (RegistrationFencingException ex) {
                LOG.warn("Discard fenced fallback registration {}:{}:{}: {}", fallbackHolder.namespaceId(),
                        fallbackHolder.selectorName(), uri.getHost(), ex.getMessage());
                done.add(uri);
            } catch (RuntimeException ex) {
                LOG.warn("Fallback registration {}:{}:{} failed again: {}", fallbackHolder.namespaceId(),
                        fallbackHolder.selectorName(), uri.getHost(), ex.getMessage());
            }
        }
        return done;
    }

    private String key(final String selectorName, final String namespaceId) {
        return String.join(":", selectorName, PluginNameAdapter.rpcTypeAdapter(rpcType()), namespaceId);
    }

    /**
     * Register uri 0 string.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @return the string
     */
    abstract String doRegisterURI(String selectorName, List<URIRegisterDTO> uriList, String namespaceId);

    /**
     * Heartbeat.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @return the string
     */
    abstract String doHeartbeat(String selectorName, List<URIRegisterDTO> uriList, String namespaceId);

    /**
     * Draining: mark the instances so gateways stop selecting them for new work,
     * while they keep serving the work already admitted.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @param namespaceId  the namespace id
     * @return the string
     */
    abstract String doDraining(String selectorName, List<URIRegisterDTO> uriList, String namespaceId);

    /**
     * Not ready: mark the instances so gateways stop selecting them for new work
     * until an explicit ready event.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @param namespaceId  the namespace id
     * @return the string
     */
    abstract String doNotReady(String selectorName, List<URIRegisterDTO> uriList, String namespaceId);

    /**
     * Ready: release the not-ready and draining markers so new work is admitted again.
     *
     * @param selectorName the selector name
     * @param uriList      the uri list
     * @param namespaceId  the namespace id
     * @return the string
     */
    abstract String doReady(String selectorName, List<URIRegisterDTO> uriList, String namespaceId);

    /**
     * The type Fall holder.
     */
    private record FallbackHolder(String selectorName, List<URIRegisterDTO> uriList, String namespaceId) {

        /**
         * Instantiates a new Fall holder.
         *
         * @param selectorName the selector name
         * @param uriList      the uri list
         */
        private FallbackHolder {
            // the holder owns its list, whatever the caller does with its own
            uriList = Collections.unmodifiableList(new ArrayList<>(ListUtils.emptyIfNull(uriList)));
        }

        /**
         * Gets selector name.
         *
         * @return the selector name
         */
        @Override
        public String selectorName() {
            return selectorName;
        }

        /**
         * Gets uri list.
         *
         * @return the uri list
         */
        @Override
        public List<URIRegisterDTO> uriList() {
            return uriList;
        }

        /**
         * Gets namespace id.
         *
         * @return the namespace id
         */
        @Override
        public String namespaceId() {
            return namespaceId;
        }

        /**
         * Adds newer registrations; one of an address already pending replaces it.
         *
         * @param newer the newer registrations
         * @return the merged holder
         */
        private FallbackHolder merge(final List<URIRegisterDTO> newer) {
            Map<String, URIRegisterDTO> byAddress = byAddress(uriList);
            byAddress.putAll(byAddress(newer));
            return new FallbackHolder(selectorName, new ArrayList<>(byAddress.values()), namespaceId);
        }

        /**
         * Removes the registrations of the given addresses.
         *
         * @param registered the registrations that are done
         * @return the holder of what is left, or null when nothing is left
         */
        private FallbackHolder without(final List<URIRegisterDTO> registered) {
            Map<String, URIRegisterDTO> byAddress = byAddress(uriList);
            registered.forEach(uri -> byAddress.remove(address(uri)));
            if (byAddress.isEmpty()) {
                return null;
            }
            return new FallbackHolder(selectorName, new ArrayList<>(byAddress.values()), namespaceId);
        }

        private static Map<String, URIRegisterDTO> byAddress(final List<URIRegisterDTO> uris) {
            Map<String, URIRegisterDTO> byAddress = new LinkedHashMap<>();
            uris.forEach(uri -> byAddress.put(address(uri), uri));
            return byAddress;
        }

        private static String address(final URIRegisterDTO uri) {
            return String.join(":", uri.getHost(), String.valueOf(uri.getPort()));
        }
    }

    /**
     * The type Fallback register task.
     */
    private static final class FallbackRegisterTask extends AbstractRetryTask {

        private final FallbackShenyuClientRegisterService registerService;

        /**
         * Instantiates a new Abstract retry task.
         *
         * @param key             the key
         * @param registerService the register service
         */
        FallbackRegisterTask(final String key, final FallbackShenyuClientRegisterService registerService) {
            super(key, TimeUnit.SECONDS.toMillis(5), -1);
            this.registerService = registerService;
        }

        /**
         * Do retry.
         *
         * @param key       the key
         * @param timerTask the timer task
         */
        @Override
        protected void doRetry(final String key, final TimerTask timerTask) {
            registerService.recover(key);
        }
    }
}
