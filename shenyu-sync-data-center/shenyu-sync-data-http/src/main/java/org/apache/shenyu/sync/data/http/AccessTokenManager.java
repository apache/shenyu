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
import okhttp3.MediaType;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.RequestBody;
import okhttp3.Response;
import okhttp3.ResponseBody;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.AesUtils;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.util.Assert;

import java.io.IOException;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

/**
 * AccessTokenManager.
 */
public class AccessTokenManager {

    public static final Logger LOG = LoggerFactory.getLogger(AccessTokenManager.class);

    private static final MediaType JSON_MEDIA_TYPE = MediaType.parse("application/json; charset=utf-8");

    /**
     * the access token.
     */
    private volatile String accessToken;

    /**
     * TTL of token in seconds.
     */
    private long tokenExpiredTime;

    /**
     * Last timestamp refresh security info from server.
     */
    private long lastRefreshTime;

    /**
     * Time window to refresh security info in seconds.
     */
    private long tokenRefreshWindow;

    /**
     * The admin server that answered the last successful login.
     */
    private volatile String lastSuccessfulServer;

    private final OkHttpClient okHttpClient;

    private final HttpConfig httpConfig;

    private final ScheduledExecutorService executorService;

    /**
     * Construct.
     *
     * @param okHttpClient the rest okHttpClient.
     * @param httpConfig   the config.
     */
    public AccessTokenManager(final OkHttpClient okHttpClient, final HttpConfig httpConfig) {
        this.okHttpClient = okHttpClient;
        this.httpConfig = httpConfig;
        this.executorService = new ScheduledThreadPoolExecutor(1, ShenyuThreadFactory.create("http-long-polling-client-token-refresh", true));
        this.start(Lists.newArrayList(Splitter.on(",").split(httpConfig.getUrl())));
    }

    /**
     * server login.
     *
     * @param servers server list.
     */
    public void login(final List<String> servers) {
        if ((System.currentTimeMillis() - lastRefreshTime) < (tokenExpiredTime - tokenRefreshWindow)) {
            return;
        }
        for (String server : orderedServers(servers)) {
            if (this.loginWithRetry(server)) {
                this.lastRefreshTime = System.currentTimeMillis();
                return;
            }
        }
    }

    /**
     * Order the configured servers so that the one that answered last is tried first.
     *
     * @param servers server list.
     * @return the ordered server list.
     */
    private List<String> orderedServers(final List<String> servers) {
        final String preferred = this.lastSuccessfulServer;
        if (Objects.isNull(preferred) || !servers.contains(preferred)) {
            return servers;
        }
        final List<String> ordered = Lists.newArrayList();
        ordered.add(preferred);
        servers.stream().filter(server -> !server.equals(preferred)).forEach(ordered::add);
        return ordered;
    }

    /**
     * Log in against one server, retrying once when the server does not answer in time.
     *
     * @param server the server to log in against.
     * @return true when the server answered with a usable token.
     */
    private boolean loginWithRetry(final String server) {
        LoginResult result = this.doLoginDetailed(server);
        if (LoginResult.UNREACHABLE == result) {
            LOG.warn("get token from server : [{}] did not answer, retry once", server);
            result = this.doLoginDetailed(server);
        }
        if (LoginResult.SUCCESS == result) {
            this.lastSuccessfulServer = server;
            return true;
        }
        return false;
    }

    /**
     * Log in against one server.
     *
     * @param server the server to log in against.
     * @return true when the server answered with a usable token.
     */
    private boolean doLogin(final String server) {
        return LoginResult.SUCCESS == this.doLoginDetailed(server);
    }

    private LoginResult doLoginDetailed(final String server) {

        String password = httpConfig.getPassword();
        if (StringUtils.isNotBlank(httpConfig.getAesSecretKey()) && StringUtils.isNotBlank(httpConfig.getAesSecretIv())) {
            password = AesUtils.cbcEncrypt(httpConfig.getAesSecretKey(), httpConfig.getAesSecretIv(), httpConfig.getPassword());
        }

        Map<String, String> loginBody = new HashMap<>(2);
        loginBody.put(Constants.LOGIN_NAME, httpConfig.getUsername());
        loginBody.put(Constants.PASS_WORD, password);
        RequestBody requestBody = RequestBody.create(GsonUtils.getInstance().toJson(loginBody), JSON_MEDIA_TYPE);
        String url = server + Constants.LOGIN_PATH;
        Request request = new Request.Builder().url(url).post(requestBody).build();

        try (Response response = this.okHttpClient.newCall(request).execute()) {
            if (!response.isSuccessful()) {
                LOG.warn("get token from server : [{}] rejected with status {}", server, response.code());
                return LoginResult.REJECTED;
            }
            ResponseBody responseBody = response.body();
            Assert.notNull(responseBody, "Resolve response body failed.");
            String result = responseBody.string();
            Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
            if (Objects.isNull(resultMap)
                    || !String.valueOf(CommonErrorCode.SUCCESSFUL).equals(String.valueOf(resultMap.get(Constants.ADMIN_RESULT_CODE)))) {
                LOG.warn("get token from server : [{}] returned an unexpected result", server);
                return LoginResult.REJECTED;
            }
            String tokenJson = GsonUtils.getInstance().toJson(resultMap.get(Constants.ADMIN_RESULT_DATA));
            LOG.info("login success: {} ", tokenJson);
            Map<String, Object> tokenMap = GsonUtils.getInstance().convertToMap(tokenJson);
            if (Objects.isNull(tokenMap)) {
                LOG.warn("get token from server : [{}] returned null data", server);
                return LoginResult.REJECTED;
            }
            Object token = tokenMap.get(Constants.ADMIN_RESULT_TOKEN);
            Object expiredTime = tokenMap.get(Constants.ADMIN_RESULT_EXPIRED_TIME);
            if (!(token instanceof String) || StringUtils.isBlank((String) token)) {
                LOG.warn("get token from server : [{}] missing/invalid token", server);
                return LoginResult.REJECTED;
            }
            if (!(expiredTime instanceof Number)) {
                LOG.warn("get token from server : [{}] missing/invalid expired time", server);
                return LoginResult.REJECTED;
            }
            this.accessToken = (String) token;
            this.tokenExpiredTime = ((Number) expiredTime).longValue();
            this.tokenRefreshWindow = this.tokenExpiredTime / 10;
            return LoginResult.SUCCESS;
        } catch (IOException e) {
            LOG.warn("get token from server : [{}] is unreachable", server, e);
            return LoginResult.UNREACHABLE;
        } catch (RuntimeException e) {
            LOG.warn("get token from server : [{}] returned an unexpected response", server, e);
            return LoginResult.REJECTED;
        }
    }

    private void start(final List<String> servers) {
        this.login(servers);
        this.executorService.scheduleWithFixedDelay(() -> {
            try {
                this.login(servers);
            } catch (Exception e) {
                LOG.error("refresh access token error", e);
            }
        }, 5000, 5000, TimeUnit.MILLISECONDS);
    }

    /**
     * get access token.
     *
     * @return the access token
     */
    public String getAccessToken() {
        return accessToken;
    }

    /**
     * The result of a single login attempt against one admin server.
     */
    private enum LoginResult {

        /**
         * The admin server returned a usable token.
         */
        SUCCESS,

        /**
         * The admin server answered but the answer was not usable.
         */
        REJECTED,

        /**
         * The admin server did not answer in time.
         */
        UNREACHABLE
    }
}
