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

package org.apache.shenyu.sync.data.http;

import com.google.common.base.Splitter;
import com.google.common.collect.Lists;
import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParseException;
import okhttp3.Headers;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.RequestBody;
import okhttp3.Response;
import okhttp3.ResponseBody;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.BoundServerPort;
import org.apache.shenyu.common.utils.DigestUtils;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.SystemInfoUtils;
import org.apache.shenyu.common.utils.ThreadUtils;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;
import org.apache.shenyu.sync.data.api.SyncDataService;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.apache.shenyu.sync.data.http.refresh.DataRefreshFactory;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.web.context.WebServerInitializedEvent;
import org.springframework.context.event.EventListener;
import org.springframework.http.HttpStatus;
import org.springframework.util.Assert;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.util.UriComponentsBuilder;

import java.io.IOException;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.OptionalInt;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * HTTP long polling implementation.
 */
public class HttpSyncDataService implements SyncDataService {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(HttpSyncDataService.class);

    private static final AtomicBoolean RUNNING = new AtomicBoolean(false);

    private static final int UNCHANGED_POLL_DELAY_SECONDS = 5;

    // Older Admin versions already compare digest,timestamp. "0" cannot match an MD5 and
    // timestamp zero allows redelivery even if Admin rolled back to an older snapshot.
    private static final String UNAPPLIED_RULE_VERSION = "0,0";

    private ExecutorService executor;

    private final List<String> serverList;

    private final List<Channel> sources;

    private final boolean compactDiscoveryPayload;

    private final DataRefreshFactory factory;

    private final AccessTokenManager accessTokenManager;

    private final OkHttpClient okHttpClient;

    private final ShenyuConfig shenyuConfig;

    /**
     * Port of the application listener. Zero until the server initialization event.
     */
    private volatile int boundPort;

    public HttpSyncDataService(final HttpConfig httpConfig,
                               final PluginDataSubscriber pluginDataSubscriber,
                               final OkHttpClient okHttpClient,
                               final List<MetaDataSubscriber> metaDataSubscribers,
                               final List<AuthDataSubscriber> authDataSubscribers,
                               final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                               final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                               final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                               final AccessTokenManager accessTokenManager,
                               final ShenyuConfig shenyuConfig) {
        this.compactDiscoveryPayload = httpConfig.isCompactDiscoveryPayload();
        this.accessTokenManager = accessTokenManager;
        this.factory = new DataRefreshFactory(
                pluginDataSubscriber,
                metaDataSubscribers,
                authDataSubscribers,
                proxySelectorDataSubscribers,
                discoveryUpstreamDataSubscribers,
                aiProxyApiKeyDataSubscribers,
                StringUtils.defaultIfBlank(shenyuConfig.getNamespace(), Constants.SYS_DEFAULT_NAMESPACE_ID)
        );
        this.serverList = Lists.newArrayList(Splitter.on(",").split(httpConfig.getUrl()));
        ConfigLifecycleRecorder recorder = ConfigLifecycleRecorder.of(pluginDataSubscriber);
        this.sources = serverList.stream().map(server -> recorder.channel(false)).toList();
        this.okHttpClient = okHttpClient;
        this.shenyuConfig = shenyuConfig;
        this.start();
    }

    /**
     * Record the application listener port. The management server and any port that is not yet bound
     * are ignored, so long polling does not publish a placeholder.
     *
     * @param event web server initialization event
     */
    @EventListener
    public void onWebServerInitialized(final WebServerInitializedEvent event) {
        if (Objects.isNull(event.getWebServer()) || Objects.isNull(event.getApplicationContext())) {
            return;
        }
        OptionalInt resolved = BoundServerPort.resolve(event.getApplicationContext().getServerNamespace(), event.getWebServer().getPort());
        if (resolved.isEmpty()) {
            LOG.debug("Ignore http sync port from namespace {} port {}", event.getApplicationContext().getServerNamespace(), event.getWebServer().getPort());
            return;
        }
        int observed = resolved.getAsInt();
        if (boundPort == observed) {
            return;
        }
        boundPort = observed;
        LOG.info("Application server bound on port {}, http sync will report it", observed);
    }

    private void start() {
        // It could be initialized multiple times, so you need to control that.
        if (RUNNING.compareAndSet(false, true)) {
            // The admin checks the access token, so the token has to be there before the first
            // fetch. The login is bounded by its own budget and does not block the construction
            // of the token manager.
            this.accessTokenManager.login();
            // fetch all group configs.
            this.fetchGroupConfig(ConfigGroupEnum.values());
            int threadSize = serverList.size();
            this.executor = new ThreadPoolExecutor(threadSize, threadSize, 60L, TimeUnit.SECONDS,
                    new LinkedBlockingQueue<>(),
                    ShenyuThreadFactory.create("http-long-polling", true));
            // start long polling, each server creates a thread to listen for changes.
            for (int index = 0; index < threadSize; index++) {
                this.executor.execute(new HttpLongPollingTask(serverList.get(index), sources.get(index)));
            }
        } else {
            LOG.info("shenyu http long polling was started, executor=[{}]", executor);
        }
    }

    private void fetchGroupConfig(final ConfigGroupEnum... groups) throws ShenyuException {
        for (int index = 0; index < this.serverList.size(); index++) {
            String server = serverList.get(index);
            try {
                this.doFetchGroupConfig(server, sources.get(index), groups);
                break;
            } catch (ShenyuException e) {
                // no available server, throw exception.
                if (index >= serverList.size() - 1) {
                    throw e;
                }
                LOG.warn("fetch config fail, try another one: {}", serverList.get(index + 1));
            }
        }
    }

    private void doFetchGroupConfig(final String server, final Channel source, final ConfigGroupEnum... groups) {
        StringBuilder params = new StringBuilder();
        for (ConfigGroupEnum groupKey : groups) {
            params.append("groupKeys").append("=").append(groupKey.name()).append("&");
        }
        params.append("namespaceId").append("=").append(shenyuConfig.getNamespace());
        String url = server + Constants.SHENYU_ADMIN_PATH_CONFIGS_FETCH + "?" + StringUtils.removeEnd(params.toString(), "&");
        LOG.info("request configs: [{}]", url);
        String json;
        Request.Builder builder = new Request.Builder().url(url)
                .addHeader(Constants.X_ACCESS_TOKEN, this.accessTokenManager.getAccessToken());
        if (compactDiscoveryPayload) {
            builder.header(Constants.X_SHENYU_DISCOVERY_PAYLOAD, Constants.COMPACT_DISCOVERY_PAYLOAD_V1);
        }
        Request request = builder.get().build();
        try (Response response = okHttpClient.newCall(request).execute()) {
            if (!response.isSuccessful()) {
                discardRejectedToken(request, response);
                source.signal(Signal.TRANSPORT_ERROR, 0);
                String message = String.format("fetch config fail from server[%s], http status code[%s]", url, response.code());
                LOG.warn(message);
                throw new ShenyuException(message);
            }
            ResponseBody responseBody = response.body();
            Assert.notNull(responseBody, "Resolve response responseBody failed.");
            json = responseBody.string();
        } catch (IOException e) {
            source.signal(Signal.TRANSPORT_ERROR, 0);
            String message = String.format("fetch config fail from server[%s], %s", url, e.getMessage());
            LOG.warn(message);
            throw new ShenyuException(message, e);
        }
        applyFetchedGroups(server, source, groups, json);
    }

    private void applyFetchedGroups(final String server, final Channel source, final ConfigGroupEnum[] groups, final String json) {
        boolean updated = this.updateCacheWithJson(json, source);
        // A successful update to another group must not bypass the retry delay for failed rules.
        final int retryDelay = Arrays.asList(groups).contains(ConfigGroupEnum.RULE) ? factory.ruleRecoveryDelaySeconds() : 0;
        if (updated && retryDelay == 0) {
            if (LOG.isDebugEnabled()) {
                LOG.debug("get latest configs, server: [{}], size: {}, md5: {}", server, json.length(), DigestUtils.md5Hex(json));
            }
            return;
        }
        LOG.info("Configuration from [{}] was unchanged or not fully applied, delaying the next poll", server);
        ThreadUtils.sleep(TimeUnit.SECONDS, retryDelay > 0 ? retryDelay : UNCHANGED_POLL_DELAY_SECONDS);
    }


    /**
     * update local cache.
     *
     * @param json the response from config server.
     * @param source the poller that received this response
     * @return true: the local cache was updated. false: not updated.
     */
    private boolean updateCacheWithJson(final String json, final Channel source) {
        JsonObject data;
        try {
            JsonObject response = GsonUtils.getGson().fromJson(json, JsonObject.class);
            data = Objects.requireNonNull(response.getAsJsonObject("data"), "Missing HTTP configuration data");
        } catch (RuntimeException error) {
            source.signal(Signal.PARSE_ERROR, 0);
            throw error;
        }
        return factory.executor(data, StringUtils.defaultIfBlank(shenyuConfig.getNamespace(), Constants.SYS_DEFAULT_NAMESPACE_ID), source);
    }

    private Request listenerRequest(final String server) {
        MultiValueMap<String, String> params = new LinkedMultiValueMap<>(8);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            // The server may already have rolled back to the last good digest.
            if (group == ConfigGroupEnum.RULE && factory.ruleRecoveryDelaySeconds() > 0) {
                params.put(group.name(), Lists.newArrayList(UNAPPLIED_RULE_VERSION));
                continue;
            }
            ConfigData<?> cacheConfig = factory.cacheConfigData(group);
            if (Objects.nonNull(cacheConfig)) {
                String value = String.join(",", cacheConfig.getMd5(), String.valueOf(cacheConfig.getLastModifyTime()));
                params.put(group.name(), Lists.newArrayList(value));
            }
        }
        params.put("namespaceId", Lists.newArrayList(shenyuConfig.getNamespace()));
        LOG.debug("listener params: [{}]", params);
        Headers.Builder headerBuilder = new Headers.Builder()
                .add(Constants.X_ACCESS_TOKEN, this.accessTokenManager.getAccessToken())
                .add("Content-Type", "application/x-www-form-urlencoded")
                .add(InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO, SystemInfoUtils.getSystemInfo());
        int port = boundPort;
        if (port > 0) {
            headerBuilder.add("X-Real-PORT", String.valueOf(port));
        }
        Headers headers = headerBuilder.build();
        String listenerUrl = server + Constants.SHENYU_ADMIN_PATH_CONFIGS_LISTENER;
        String uri = UriComponentsBuilder.fromHttpUrl(listenerUrl).queryParams(params).build(true).toUriString();
        return new Request.Builder()
                .url(uri)
                .headers(headers)
                .post(RequestBody.create("", null))
                .build();
    }

    private void doLongPolling(final String server, final Channel source) {
        Request request = listenerRequest(server);
        JsonArray groupJson;
        try (Response response = okHttpClient.newCall(request).execute()) {
            if (!response.isSuccessful()) {
                discardRejectedToken(request, response);
                source.signal(Signal.TRANSPORT_ERROR, 0);
                String message = String.format("listener configs fail, server:[%s], http status code[%s]", server, response.code());
                throw new ShenyuException(message);
            }
            ResponseBody responseBody = response.body();
            Assert.notNull(responseBody, "Resolve response body failed.");
            String json = responseBody.string();
            LOG.info("listener result, server: [{}], size: {} chars", server, json.length());
            JsonElement responseFromServer = GsonUtils.getGson().fromJson(json, JsonElement.class);
            if (Objects.isNull(responseFromServer) || responseFromServer.isJsonNull()) {
                return;
            }
            JsonElement element = responseFromServer.getAsJsonObject().get("data");
            if (Objects.isNull(element) || element.isJsonNull()) {
                return;
            }
            groupJson = element.getAsJsonArray();
        } catch (JsonParseException | IllegalStateException error) {
            source.signal(Signal.PARSE_ERROR, 0);
            throw error;
        } catch (IOException e) {
            source.signal(Signal.TRANSPORT_ERROR, 0);
            String message = String.format("listener configs fail, server:[%s], %s", server, e.getMessage());
            throw new ShenyuException(message, e);
        }

        fetchChanges(server, source, groupJson);
    }

    private void discardRejectedToken(final Request request, final Response response) {
        if (response.code() == HttpStatus.UNAUTHORIZED.value()) {
            accessTokenManager.discard(request.header(Constants.X_ACCESS_TOKEN));
        }
    }

    private void fetchChanges(final String server, final Channel source, final JsonArray groupJson) {
        if (Objects.nonNull(groupJson) && !groupJson.isEmpty()) {
            // fetch group configuration async.
            ConfigGroupEnum[] changedGroups;
            try {
                changedGroups = GsonUtils.getGson().fromJson(groupJson, ConfigGroupEnum[].class);
                // Gson decodes unknown enum names as null. Keep these failures on the polling retry path.
                for (ConfigGroupEnum group : changedGroups) {
                    Objects.requireNonNull(group, "Unknown HTTP configuration group");
                }
            } catch (RuntimeException error) {
                source.signal(Signal.PARSE_ERROR, 0);
                throw error;
            }
            LOG.info("Group config changed: {}", Arrays.toString(changedGroups));
            this.doFetchGroupConfig(server, source, changedGroups);
        }
    }

    @Override
    public void close() {
        RUNNING.set(false);
        sources.forEach(source -> source.signal(Signal.DISCONNECTED, 0));
        if (Objects.nonNull(executor)) {
            executor.shutdownNow();
            // help gc
            executor = null;
        }
    }

    class HttpLongPollingTask implements Runnable {

        private final String server;

        private final Channel source;

        HttpLongPollingTask(final String server) {
            this(server, Channel.NONE);
        }

        HttpLongPollingTask(final String server, final Channel source) {
            this.source = source;
            this.server = server;
        }

        @Override
        public void run() {
            while (polling()) {
                int retryTimes = 10;
                for (int time = 1; time <= retryTimes && polling(); time++) {
                    try {
                        //do long polling.
                        doLongPolling(server, source);
                        break;
                    } catch (Exception e) {
                        if (!polling()) {
                            return;
                        }
                        // print warnning LOG.
                        if (time < retryTimes) {
                            LOG.warn("Long polling failed, tried {} times, {} times left, will be suspended for a while! {}",
                                    time, retryTimes - time, e.getMessage());
                            ThreadUtils.sleep(TimeUnit.SECONDS, 5);
                            continue;
                        }
                        // print error, then suspended for a while.
                        LOG.error("Long polling failed, try again after 5 minutes!", e);
                        ThreadUtils.sleep(TimeUnit.MINUTES, 5);
                    }
                }
            }
            LOG.warn("Stop http long polling.");
        }

        private boolean polling() {
            return RUNNING.get() && !Thread.currentThread().isInterrupted();
        }
    }
}
