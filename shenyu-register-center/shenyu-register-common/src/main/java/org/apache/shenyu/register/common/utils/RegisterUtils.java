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

package org.apache.shenyu.register.common.utils;

import okhttp3.Headers;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.common.protocol.RegistrationLeaseProtocol;
import org.apache.shenyu.register.common.protocol.RegistrationProtocol;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

import static org.apache.shenyu.common.constant.Constants.SUCCESS;

/**
 * RegisterUtils.
 *
 * <p>Registration, heartbeat and unregistration responses other than {@link Constants#SUCCESS}
 * propagate through the existing {@link IOException} contract. Registration failures use the
 * repository's bounded failback policy, including validation-error responses: the text response
 * contract cannot reliably distinguish permanent errors from transient failures. Heartbeat and
 * unregistration failures are handled by the caller without enqueueing a registration retry.
 */
public final class RegisterUtils {

    private static final Logger LOGGER = LoggerFactory.getLogger(RegisterUtils.class);

    private RegisterUtils() {
    }

    /**
     * Do register.
     *
     * @param json        the json
     * @param url         the url
     * @param type        the type
     * @param accessToken the token
     * @throws IOException the io exception
     */
    public static void doRegister(final String json, final String url, final String type, final String accessToken) throws IOException {
        if (StringUtils.isBlank(accessToken)) {
            LOGGER.error("{} client register error accessToken is null, please check the config : {} ", type, json);
            return;
        }
        Headers headers = registrationHeaders(accessToken);
        String result = OkHttpTools.getInstance().postWithStatusCheck(url, json, headers);
        if (Objects.equals(SUCCESS, result)) {
            LOGGER.info("{} client register success: {} ", type, json);
        } else {
            LOGGER.error("{} client register error: {} ", type, json);
            throw new IOException("Admin returned a non-success response for " + type + " registration at " + url);
        }
    }
    
    /**
     * Do register.
     *
     * @param json the json
     * @param url  the url
     * @param type the type
     * @throws IOException the io exception
     */
    public static void doRegister(final String json, final String url, final String type) throws IOException {
        String result = OkHttpTools.getInstance().post(url, json, registrationHeaders(null));
        if (Objects.equals(SUCCESS, result)) {
            LOGGER.info("{} client register success: {} ", type, json);
        } else {
            LOGGER.error("{} client register error: {} ", type, json);
            throw new IOException("Admin returned a non-success response for " + type + " registration at " + url);
        }
    }

    /**
     * Do heartbeat.
     *
     * @param json        the json
     * @param url         the url
     * @param type        the type
     * @param accessToken the token
     * @throws IOException the io exception
     */
    public static void doHeartBeat(final String json, final String url, final String type, final String accessToken) throws IOException {
        if (StringUtils.isBlank(accessToken)) {
            LOGGER.error("{} client heartbeat error accessToken is null, please check the config : {} ", type, json);
            return;
        }
        Headers headers = registrationHeaders(accessToken);
        String result = OkHttpTools.getInstance().postWithStatusCheck(url, json, headers);
        if (Objects.equals(SUCCESS, result)) {
            LOGGER.info("{} success: {} ", type, json);
        } else {
            LOGGER.error("{} error: {} ", type, json);
            throw new IOException("Admin returned a non-success response for " + type + " at " + url);
        }
    }
    
    /**
     * Do unregister.
     *
     * @param json        the json
     * @param url         the url
     * @param accessToken the token
     * @throws IOException the io exception
     */
    public static void doUnregister(final String json, final String url, final String accessToken) throws IOException {
        if (StringUtils.isBlank(accessToken)) {
            LOGGER.error("{} client unregister error accessToken is null, please check the config : {} ", Constants.URI, json);
            return;
        }
        Headers headers = registrationHeaders(accessToken);
        String result = OkHttpTools.getInstance().postWithStatusCheck(url, json, headers);
        if (Objects.equals(SUCCESS, result)) {
            LOGGER.info("{} client unregister success: {} ", Constants.URI, json);
        } else {
            LOGGER.error("{} client unregister error: {} ", Constants.URI, json);
            throw new IOException("Admin returned a non-success response for unregistration at " + url);
        }
    }

    /**
     * Do heartbeat with the registration lease capability and return the raw response
     * body. Unlike {@link #doHeartBeat(String, String, String, String)}, the body is
     * not required to equal the legacy success marker: a lease-capable Admin answers
     * with a structured lease document, a legacy Admin with the plain-text marker, and
     * the caller distinguishes the two shapes.
     *
     * @param json        the json
     * @param url         the url
     * @param type        the type
     * @param accessToken the token
     * @return the raw response body after the status check
     * @throws IOException the io exception
     */
    public static String doLeaseHeartBeat(final String json, final String url, final String type, final String accessToken) throws IOException {
        if (StringUtils.isBlank(accessToken)) {
            LOGGER.error("{} client heartbeat error accessToken is null, please check the config : {} ", type, json);
            return StringUtils.EMPTY;
        }
        Headers headers = registrationHeaders(accessToken).newBuilder()
                .add(RegistrationProtocol.CAPABILITIES_HEADER, RegistrationLeaseProtocol.CAPABILITY)
                .build();
        return OkHttpTools.getInstance().postWithStatusCheck(url, json, headers);
    }

    private static Headers registrationHeaders(final String accessToken) {
        Headers.Builder headers = new Headers.Builder().add(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1);
        if (Objects.nonNull(accessToken)) {
            headers.add(Constants.X_ACCESS_TOKEN, accessToken);
        }
        return headers.build();
    }

    /**
     * Do login.
     *
     * @param username the username
     * @param password the password
     * @param url      the ulr
     * @return Optional token
     * @throws IOException the io exception
     */
    public static Optional<Object> doLogin(final String username, final String password, final String url) throws IOException {
        Map<String, Object> loginMap = new HashMap<>(2);
        loginMap.put(Constants.LOGIN_NAME, username);
        loginMap.put(Constants.PASS_WORD, password);
        String result = OkHttpTools.getInstance().post(url, GsonUtils.getInstance().toJson(loginMap));
        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        if (!String.valueOf(CommonErrorCode.SUCCESSFUL).equals(String.valueOf(resultMap.get(Constants.ADMIN_RESULT_CODE)))) {
            return Optional.empty();
        }
        String tokenJson = GsonUtils.getInstance().toJson(resultMap.get(Constants.ADMIN_RESULT_DATA));
        LOGGER.info("login success: {} ", tokenJson);
        Map<String, Object> tokenMap = GsonUtils.getInstance().convertToMap(tokenJson);
        return Optional.ofNullable(tokenMap.get(Constants.ADMIN_RESULT_TOKEN));
    }
}
