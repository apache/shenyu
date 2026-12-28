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
import okhttp3.Call;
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
import java.io.InterruptedIOException;
import java.net.ConnectException;
import java.net.SocketTimeoutException;
import java.net.UnknownHostException;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import javax.net.ssl.SSLException;

/**
 * AccessTokenManager.
 */
public class AccessTokenManager implements AutoCloseable {

    public static final Logger LOG = LoggerFactory.getLogger(AccessTokenManager.class);

    /**
     * The default timeout of one single login call. The long poll read timeout of the sync client
     * is a long poll value and far too long for a login that has to fail over to the next admin, so
     * the login uses a dedicated and much shorter budget of its own.
     */
    static final long DEFAULT_LOGIN_CALL_TIMEOUT_MILLIS = TimeUnit.SECONDS.toMillis(30);

    /**
     * The default budget of one whole login phase. Every attempt inside the phase shares it, so the
     * phase cannot grow with the number of configured admins the way a per server timeout would.
     */
    static final long DEFAULT_LOGIN_PHASE_TIMEOUT_MILLIS = TimeUnit.SECONDS.toMillis(90);

    /**
     * The shortest time between two logins that a rejected token causes. With several admins, one of
     * them can keep rejecting a token that the others accept, and a new token would not help it.
     */
    static final long REJECTED_TOKEN_LOGIN_INTERVAL_MILLIS = TimeUnit.MINUTES.toMillis(5);

    private static final MediaType JSON_MEDIA_TYPE = MediaType.parse("application/json; charset=utf-8");

    /**
     * The message OkHttp reports when the dedicated timeout of the login call expires.
     */
    private static final String TIMEOUT_MESSAGE = "timeout";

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
     * Last timestamp a rejected token was discarded.
     */
    private long lastDiscardTime;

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
     * The normalised admin addresses taken from the configuration.
     */
    private final List<String> servers;

    private final long loginCallTimeoutMillis;

    private final long loginPhaseTimeoutMillis;

    /**
     * Construct.
     *
     * <p>The construction does not log in and never blocks. The admin may be unreachable, and the
     * caller that needs a token is the one that has to decide how long to wait for it. The
     * scheduled refresh starts right away, so the token appears as soon as an admin answers.
     *
     * @param okHttpClient the rest okHttpClient.
     * @param httpConfig   the config.
     */
    public AccessTokenManager(final OkHttpClient okHttpClient, final HttpConfig httpConfig) {
        this(okHttpClient, httpConfig, DEFAULT_LOGIN_CALL_TIMEOUT_MILLIS, DEFAULT_LOGIN_PHASE_TIMEOUT_MILLIS);
    }

    /**
     * Construct with an explicit login budget.
     *
     * @param okHttpClient           the rest okHttpClient.
     * @param httpConfig             the config.
     * @param loginCallTimeoutMillis the timeout of one login call.
     * @param loginPhaseTimeoutMillis the budget shared by all the attempts of one login phase.
     */
    AccessTokenManager(final OkHttpClient okHttpClient, final HttpConfig httpConfig,
                        final long loginCallTimeoutMillis, final long loginPhaseTimeoutMillis) {
        this.okHttpClient = okHttpClient;
        this.httpConfig = httpConfig;
        this.loginCallTimeoutMillis = loginCallTimeoutMillis;
        this.loginPhaseTimeoutMillis = loginPhaseTimeoutMillis;
        this.servers = this.parseServers(httpConfig.getUrl());
        this.executorService = new ScheduledThreadPoolExecutor(1, ShenyuThreadFactory.create("http-long-polling-client-token-refresh", true));
        this.start(this.servers);
    }

    /**
     * Log in against the configured admin addresses.
     *
     * <p>This is the entry point for the caller that needs a token before it can talk to an admin.
     * It blocks for at most the login phase budget, and it never waits longer than that no matter
     * how many admins are configured.
     */
    public void login() {
        this.login(this.servers);
    }

    /**
     * server login.
     *
     * <p>Every attempt of one call shares a single deadline, so the phase never lasts longer than
     * the login phase budget no matter how many admins are configured.
     *
     * @param servers server list.
     */
    public synchronized void login(final List<String> servers) {
        if ((System.currentTimeMillis() - lastRefreshTime) < (tokenExpiredTime - tokenRefreshWindow)) {
            return;
        }
        final List<String> normalised = this.normaliseServers(servers);
        final long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(this.loginPhaseTimeoutMillis);
        for (String server : this.orderedServers(normalised)) {
            if (this.loginWithRetry(server, deadline)) {
                this.lastRefreshTime = System.currentTimeMillis();
                return;
            }
        }
    }

    /**
     * Discard a token that an admin rejected, for example because it was revoked, so the next refresh logs in again.
     * This happens at most once per {@link #REJECTED_TOKEN_LOGIN_INTERVAL_MILLIS}.
     *
     * @param rejectedToken the token of the rejected request
     */
    public synchronized void discard(final String rejectedToken) {
        // another request may have replaced the token in the meantime
        if (Objects.isNull(rejectedToken) || !rejectedToken.equals(this.accessToken)) {
            return;
        }
        final long now = System.currentTimeMillis();
        if (now - this.lastDiscardTime < REJECTED_TOKEN_LOGIN_INTERVAL_MILLIS) {
            return;
        }
        this.lastDiscardTime = now;
        this.lastRefreshTime = 0;
    }

    /**
     * Stop the periodic refresh of the access token.
     */
    @Override
    public void close() {
        this.executorService.shutdownNow();
    }

    /**
     * Parse the configured admin addresses.
     *
     * @param url the comma separated admin addresses.
     * @return the server list.
     */
    private List<String> parseServers(final String url) {
        return this.normaliseServers(Lists.newArrayList(Splitter.on(",").splitToList(url)));
    }

    /**
     * Normalise the admin addresses and drop the duplicated ones.
     *
     * <p>The trailing slash is removed, so that two spellings of the same admin cannot be treated
     * as two different servers by the preference matching.
     *
     * @param servers the admin addresses.
     * @return the normalised server list.
     */
    private List<String> normaliseServers(final List<String> servers) {
        final List<String> normalised = Lists.newArrayList();
        for (String server : servers) {
            final String trimmed = this.normaliseServer(server);
            if (!trimmed.isEmpty() && !normalised.contains(trimmed)) {
                normalised.add(trimmed);
            }
        }
        return normalised;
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
     * <p>The retry is not free. A slow but alive admin can process the login twice, which means two
     * issued tokens and two audit entries. The retry only happens for an admin that did not answer
     * at all, and it stays inside the deadline of the login phase.
     *
     * @param server   the server to log in against.
     * @param deadline the deadline of the login phase in {@link System#nanoTime()} terms.
     * @return true when the server answered with a usable token.
     */
    private boolean loginWithRetry(final String server, final long deadline) {
        LoginResult result = this.doLogin(server, deadline);
        if (LoginResult.UNREACHABLE == result && this.remainingMillis(deadline) > 0) {
            LOG.warn("get token from server : [{}] did not answer, retry once", server);
            result = this.doLogin(server, deadline);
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
     * @param server   the server to log in against.
     * @param deadline the deadline of the login phase in {@link System#nanoTime()} terms.
     * @return the outcome of the attempt.
     */
    private LoginResult doLogin(final String server, final long deadline) {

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

        final long remainingMillis = this.remainingMillis(deadline);
        if (remainingMillis <= 0) {
            LOG.warn("get token from server : [{}] skipped, the login phase budget is used up", server);
            return LoginResult.REJECTED;
        }
        final long callTimeoutMillis = Math.min(this.loginCallTimeoutMillis, remainingMillis);
        boolean responseReceived = false;
        try {
            final Call call = this.okHttpClient.newCall(request);
            call.timeout().timeout(callTimeoutMillis, TimeUnit.MILLISECONDS);
            try (Response response = call.execute()) {
                responseReceived = true;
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
                LOG.info("login success, server: [{}], tokenIssued: true, tokenLifetimeMs: {}", server, this.tokenExpiredTime);
                return LoginResult.SUCCESS;
            }
        } catch (IOException e) {
            if (!responseReceived && this.isUnreachable(e)) {
                LOG.warn("get token from server : [{}] is unreachable", server, e);
                return LoginResult.UNREACHABLE;
            }
            LOG.warn("get token from server : [{}] failed to complete the login call", server, e);
            return LoginResult.REJECTED;
        } catch (RuntimeException e) {
            LOG.warn("get token from server : [{}] returned an unexpected response", server, e);
            return LoginResult.REJECTED;
        }
    }

    /**
     * Tell whether the failure means the admin did not answer, rather than answered badly.
     *
     * <p>Only the "no answer" failures are worth a retry. A permanent failure such as an unknown
     * host or a TLS handshake error is not, because the same admin would answer the same way again
     * and the operator needs to fail fast on it. An interrupted or cancelled call is not a retry
     * either, because the caller gave up on purpose.
     *
     * @param e the failure of the login call.
     * @return true when the admin did not answer and the attempt deserves a retry.
     */
    private boolean isUnreachable(final IOException e) {
        if (e instanceof SocketTimeoutException || e instanceof ConnectException) {
            return true;
        }
        if (e instanceof SSLException || e instanceof UnknownHostException) {
            return false;
        }
        if (e instanceof InterruptedIOException) {
            // Only the dedicated timeout of the login call is worth a retry. A plain interruption
            // means the call was cancelled or the thread was interrupted, which is not a sign that
            // the admin did not answer.
            return TIMEOUT_MESSAGE.equals(e.getMessage());
        }
        final Throwable cause = e.getCause();
        return cause instanceof SocketTimeoutException || cause instanceof ConnectException;
    }

    /**
     * The time left before the deadline of the login phase.
     *
     * @param deadline the deadline in {@link System#nanoTime()} terms.
     * @return the remaining milliseconds, zero when the deadline has passed.
     */
    private long remainingMillis(final long deadline) {
        return TimeUnit.NANOSECONDS.toMillis(deadline - System.nanoTime());
    }

    /**
     * Remove the trailing slash of an admin address.
     *
     * @param server the admin address.
     * @return the normalised admin address.
     */
    private String normaliseServer(final String server) {
        String normalised = server.trim();
        while (normalised.endsWith("/")) {
            normalised = normalised.substring(0, normalised.length() - 1);
        }
        return normalised;
    }

    /**
     * Schedule the periodic refresh of the access token.
     *
     * <p>The visibility is package private on purpose: a test can replace it to build a manager
     * without the scheduled task.
     *
     * @param servers the admin addresses.
     */
    void start(final List<String> servers) {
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
