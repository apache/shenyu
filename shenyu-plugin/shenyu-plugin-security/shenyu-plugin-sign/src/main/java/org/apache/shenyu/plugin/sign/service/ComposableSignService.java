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

package org.apache.shenyu.plugin.sign.service;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.BooleanUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.AuthParamData;
import org.apache.shenyu.common.dto.AuthPathData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.DateUtils;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.sign.api.SignParameters;
import org.apache.shenyu.plugin.sign.api.VerifyResult;
import org.apache.shenyu.plugin.sign.api.VerifySupplier;
import org.apache.shenyu.plugin.sign.cache.SignAuthDataCache;
import org.apache.shenyu.plugin.sign.extractor.SignParameterExtractor;
import org.apache.shenyu.plugin.sign.provider.SignProvider;
import org.apache.shenyu.plugin.sign.utils.AuthPathMatcher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.HttpMethod;
import org.springframework.web.server.ServerWebExchange;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.time.LocalDateTime;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.BiFunction;

/**
 * The ComposableSignService is composable SignService.
 * <pre>
 *  1. new ComposableSignService(new DefaultExtractor(), new DefaultSignProvider())
 *    Version 1: 2.5.0 SignService
 *    Version 2:Implements from <a href="https://github.com/apache/shenyu/issues/4208">#4208</a>
 *    parameters:
 *     {
 *           "alg":"HMD5",
 *           "version":"1.0.0",
 *           "appKey":"506EEB535CF740D7A755CB4B9F4A1536",
 *           "timestamp":"1571711067186"
 *     }<br>
 *   signature = Sign(base64Encoding(parameters )
 *    + Relative URL+ Body* ,secret); * indicate Optional , it
 *    depends on config.<br>
 *    Relative URL = path [ "?" query ]
 *    eg: /apache/shenyu/pulls?name=xiaoMing
 *
 *    token = base64Encoding(header) + '.'
 *    + base64Encoding(signature)
 * 2. new ComposableSignService(new CustomExtractor(), new CustomSignProvider())
 *     Customs {@link org.apache.shenyu.plugin.sign.extractor.SignParameterExtractor} and {@link org.apache.shenyu.plugin.sign.provider.SignProvider}
 *  </pre>
 */
public class ComposableSignService implements SignService {

    private static final Logger LOG = LoggerFactory.getLogger(ComposableSignService.class);

    @Value("${shenyu.sign.delay:5}")
    private int delay;

    private final SignParameterExtractor extractor;

    private final SignProvider signProvider;

    public ComposableSignService(final SignParameterExtractor extractor, final SignProvider signProvider) {

        this.extractor = extractor;

        this.signProvider = signProvider;
    }

    @Override
    public VerifyResult signatureVerify(final ServerWebExchange exchange, final String requestBody) {
        return signatureVerify(exchange, (signKey, signParameters) -> signProvider.generateSign(signKey, signParameters, requestBody));
    }

    @Override
    public VerifyResult signatureVerify(final ServerWebExchange exchange) {
        return signatureVerify(exchange, signProvider::generateSign);
    }

    private VerifyResult signatureVerify(final ServerWebExchange exchange, final BiFunction<String, SignParameters, String> signFunction) {

        final ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);

        SignParameters signParameters = extractor.extract(exchange.getRequest());

        AppAuthData appAuthData = Optional.ofNullable(signParameters.getAppKey())
                .map(key -> SignAuthDataCache.getInstance().obtainAuthData(key))
                .orElse(null);

        String requestId = exchange.getRequest().getId();
        String path = exchange.getRequest().getURI().getRawPath();
        final String requestMethod = Optional.ofNullable(exchange.getRequest().getMethod()).map(HttpMethod::name).orElse(null);
        VerifyResult result = verify(signParameters, appAuthData, signFunction, requestId, path, requestMethod);

        if (result.isSuccess()) {
            handleExchange(exchange, appAuthData, shenyuContext);
        }

        return result;
    }

    private VerifyResult verify(final SignParameters signParameters,
                                final AppAuthData appAuthData,
                                final BiFunction<String, SignParameters, String> signFunction,
                                final String requestId,
                                final String path,
                                final String requestMethod) {

        return VerifySupplier
                .apply(() -> verifySignParameters(signParameters, requestId, path))
                .and(() -> verifyExpires(signParameters))
                .and(() -> verifyAuthConfig(appAuthData, signParameters, requestId, path))
                .and(() -> verifyPath(appAuthData, signParameters, requestId, path, requestMethod))
                .and(() -> verifySign(appAuthData.getAppSecret(), signParameters, signFunction, requestId, path))
                .verify();

    }

    /**
     * An authorized path entry is either a plain path pattern (any request method) or "METHOD path" (that method only),
     * see {@link AuthPathMatcher}.
     *
     * @param appAuthData the credential
     * @param signParameters the parsed sign parameters
     * @param requestId the request id for log redaction
     * @param path the request path for log redaction
     * @param requestMethod the HTTP method of the request
     * @return the verify result
     */
    private VerifyResult verifyPath(final AppAuthData appAuthData,
                                    final SignParameters signParameters,
                                    final String requestId,
                                    final String path,
                                    final String requestMethod) {
        if (BooleanUtils.isNotTrue(appAuthData.getOpen())) {
            return VerifyResult.success();
        }

        List<AuthPathData> pathDataList = appAuthData.getPathDataList();
        if (CollectionUtils.isEmpty(pathDataList)) {
            logVerificationFailure("SIGN_PATH_NOT_CONFIGURED", requestId, path);
            return VerifyResult.fail(Constants.SIGN_PATH_NOT_EXIST);
        }

        String requestPath = signParameters.getUri().getRawPath();
        boolean match = pathDataList.stream().filter(AuthPathData::getEnabled)
                .anyMatch(e -> AuthPathMatcher.match(e.getPath(), requestMethod, signParameters.getUri().getRawPath()));
        if (!match) {
            logVerificationFailure("SIGN_PATH_NOT_MATCHED", requestId, requestPath);
            return VerifyResult.fail(Constants.SIGN_PATH_NOT_EXIST);
        }
        return VerifyResult.success();
    }

    private VerifyResult verifyAuthConfig(final AppAuthData appAuthData,
                                          final SignParameters signParameters,
                                          final String requestId,
                                          final String path) {
        if (Objects.isNull(appAuthData) || BooleanUtils.isFalse(appAuthData.getEnabled())) {
            logVerificationFailure("SIGN_APP_KEY_UNAVAILABLE", requestId, path);
            return VerifyResult.fail(Constants.SIGN_APP_KEY_IS_NOT_EXIST);
        }
        return VerifyResult.success();
    }

    private VerifyResult verifySignParameters(final SignParameters signParameters,
                                              final String requestId,
                                              final String path) {

        if (signParameters == SignParameters.VERSION_ERROR_PARAMETERS) {
            logVerificationFailure("SIGN_VERSION_ERROR", requestId, path);
            return VerifyResult.fail(Constants.SIGN_VERSION_ERROR);
        }

        boolean success = StringUtils.isNoneBlank(signParameters.getAppKey())
                && StringUtils.isNoneBlank(signParameters.getTimestamp())
                && StringUtils.isNoneBlank(signParameters.getSignature());
        if (success) {
            return VerifyResult.success();
        }
        logVerificationFailure("SIGN_PARAMS_INCOMPLETE", requestId, path);
        return VerifyResult.fail(Constants.SIGN_PARAMS_ERROR);
    }

    private VerifyResult verifyExpires(final SignParameters signParameters) {
        final long timestamp;
        try {
            timestamp = Long.parseLong(signParameters.getTimestamp());
        } catch (NumberFormatException e) {
            return VerifyResult.fail(Constants.SIGN_PARAMS_ERROR);
        }
        final LocalDateTime start = DateUtils.formatLocalDateTimeFromTimestampBySystemTimezone(timestamp);
        final LocalDateTime now = LocalDateTime.now();
        final long between = DateUtils.acquireMinutesBetween(start, now);
        if (Math.abs(between) <= delay) {
            return VerifyResult.success();
        }
        return VerifyResult.fail(String.format(ShenyuResultEnum.SIGN_TIME_IS_TIMEOUT.getMsg(), delay));
    }

    private VerifyResult verifySign(final String signKey,
                                    final SignParameters signParameters,
                                    final BiFunction<String, SignParameters, String> signFunction,
                                    final String requestId,
                                    final String path) {

        final String sign;
        try {
            sign = signFunction.apply(signKey, signParameters);
        } catch (UnsupportedOperationException e) {
            // The algorithm is named by the request, so one that cannot run fails the verification like a wrong value.
            logVerificationFailure("SIGN_ALGORITHM_UNSUPPORTED", requestId, path);
            return VerifyResult.fail(Constants.SIGN_PARAMS_ERROR);
        }

        boolean result = signatureEquals(sign, signParameters.getSignature());
        if (!result) {
            logVerificationFailure("SIGNATURE_MISMATCH", requestId, path);
            return VerifyResult.fail(Constants.SIGN_VALUE_IS_ERROR);
        }
        return VerifyResult.success();
    }

    private static void logVerificationFailure(final String reason, final String requestId, final String path) {
        LOG.error("Sign verification failed, plugin={}, reason={}, path={}, requestId={}",
                PluginEnum.SIGN.getName(),
                reason,
                StringUtils.defaultIfBlank(path, "-"),
                StringUtils.defaultIfBlank(requestId, "-"));
    }

    static boolean signatureEquals(final String expected, final String actual) {
        if (Objects.isNull(expected) || Objects.isNull(actual)) {
            return false;
        }
        return MessageDigest.isEqual(
                expected.getBytes(StandardCharsets.UTF_8),
                actual.getBytes(StandardCharsets.UTF_8));
    }

    private void handleExchange(final ServerWebExchange exchange,
                                final AppAuthData appAuthData,
                                final ShenyuContext context) {

        List<AuthParamData> paramDataList = appAuthData.getParamDataList();

        if (!CollectionUtils.isEmpty(paramDataList)) {
            String realAppName;
            if (skipSignExchange(context)) {
                String rawPath = exchange.getRequest().getURI().getRawPath();
                // get the context path from the request url
                String[] contextPath = StringUtils.split(rawPath, "/");
                if (ArrayUtils.isEmpty(contextPath)) {
                    throw new ShenyuException("Cannot find the context path(AppName) from the request url");
                }
                realAppName = contextPath[0];
            } else {
                realAppName = context.getModule();
            }
            paramDataList.stream().filter(p -> p.getAppName().equals(realAppName))
                    .map(AuthParamData::getAppParam)
                    .filter(StringUtils::isNoneBlank).findFirst()
                    .ifPresent(param -> exchange.getAttributes().put(Constants.APP_PARAM, param));
        }
    }

    private boolean skipSignExchange(final ShenyuContext context) {
        return matchesDefaultModule(context.getModule(), context.getRpcType(), PluginEnum.SPRING_CLOUD.getName())
                || matchesDefaultModule(context.getModule(), context.getRpcType(), PluginEnum.DIVIDE.getName())
                || matchesDefaultModule(context.getModule(), context.getRpcType(), PluginEnum.WEB_SOCKET.getName());
    }

    static boolean matchesDefaultModule(final String module, final String rpcType, final String pluginName) {
        if (StringUtils.isBlank(module) || StringUtils.isBlank(rpcType)) {
            return false;
        }
        int separatorIndex = pluginName.length();
        return module.length() == separatorIndex + rpcType.length() + 1
                && module.startsWith(pluginName)
                && module.charAt(separatorIndex) == '-'
                && module.regionMatches(separatorIndex + 1, rpcType, 0, rpcType.length());
    }
}
