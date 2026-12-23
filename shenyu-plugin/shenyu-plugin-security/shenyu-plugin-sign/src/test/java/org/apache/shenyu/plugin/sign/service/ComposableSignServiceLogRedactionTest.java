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

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.sign.api.SignParameters;
import org.apache.shenyu.plugin.sign.api.VerifyResult;
import org.apache.shenyu.plugin.sign.extractor.DefaultExtractor;
import org.apache.shenyu.plugin.sign.provider.DefaultSignProvider;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.LoggerFactory;
import org.springframework.test.util.ReflectionTestUtils;

import java.net.URI;
import java.util.function.BiFunction;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests that sign verification failure logs never expose signatures, query strings or parameter values.
 */
class ComposableSignServiceLogRedactionTest {

    private static final String ACCEPTED_SIGNATURE = "accepted-secret-signature-value";

    private static final String GENERATED_SIGNATURE = "generated-secret-signature-value";

    private static final String QUERY_SECRET = "query-secret-value";

    private static final String PARAM_SECRET = "param-secret-value";

    private ComposableSignService signService;

    private Logger logger;

    private ListAppender<ILoggingEvent> appender;

    @BeforeEach
    void setUp() {
        signService = new ComposableSignService(new DefaultExtractor(), new DefaultSignProvider());
        logger = (Logger) LoggerFactory.getLogger(ComposableSignService.class);
        appender = new ListAppender<>();
        appender.setContext(logger.getLoggerContext());
        appender.start();
        logger.addAppender(appender);
    }

    @AfterEach
    void tearDown() {
        logger.detachAppender(appender);
    }

    @Test
    void testSignatureMismatchLogsReasonContextAndRequestIdWithoutSecrets() {
        SignParameters parameters = new SignParameters("1.0.0", "app-key", "1700000000000", ACCEPTED_SIGNATURE,
                URI.create("/api/orders?token=" + QUERY_SECRET), "MD5");
        parameters.setParameters("{\"password\":\"" + PARAM_SECRET + "\"}");
        BiFunction<String, SignParameters, String> signFunction = (key, params) -> GENERATED_SIGNATURE;

        VerifyResult result = ReflectionTestUtils.invokeMethod(
                signService, "verifySign", "secret", parameters, signFunction, "req-123", "/api/orders");

        assertEquals(VerifyResult.fail(Constants.SIGN_VALUE_IS_ERROR), result);
        String logs = capturedLogs();
        assertTrue(logs.contains("Sign verification failed"), logs);
        assertTrue(logs.contains("plugin=sign"), logs);
        assertTrue(logs.contains("reason=SIGNATURE_MISMATCH"), logs);
        assertTrue(logs.contains("path=/api/orders"), logs);
        assertTrue(logs.contains("requestId=req-123"), logs);
        assertFalse(logs.contains(ACCEPTED_SIGNATURE), logs);
        assertFalse(logs.contains(GENERATED_SIGNATURE), logs);
        assertFalse(logs.contains(QUERY_SECRET), logs);
        assertFalse(logs.contains(PARAM_SECRET), logs);
        assertFalse(logs.contains("password"), logs);
    }

    @Test
    void testIncompleteParametersDoNotLogRawSignParameters() {
        SignParameters parameters = new SignParameters("1.0.0", "app-key", "1700000000000", "",
                URI.create("/api/orders?token=" + QUERY_SECRET), "MD5");
        parameters.setParameters("{\"password\":\"" + PARAM_SECRET + "\"}");

        VerifyResult result = ReflectionTestUtils.invokeMethod(
                signService, "verifySignParameters", parameters, "req-456", "/api/orders");

        assertEquals(VerifyResult.fail(Constants.SIGN_PARAMS_ERROR), result);
        String logs = capturedLogs();
        assertTrue(logs.contains("reason=SIGN_PARAMS_INCOMPLETE"), logs);
        assertTrue(logs.contains("requestId=req-456"), logs);
        assertFalse(logs.contains(QUERY_SECRET), logs);
        assertFalse(logs.contains(PARAM_SECRET), logs);
        assertFalse(logs.contains("SignParameters{"), logs);
    }

    @Test
    void testSignParametersToStringRedactsSignatureUriQueryAndParameters() {
        SignParameters parameters = new SignParameters("1.0.0", "app-key", "1700000000000", ACCEPTED_SIGNATURE,
                URI.create("/api/orders?token=" + QUERY_SECRET + "#frag"), "MD5");
        parameters.setParameters("{\"password\":\"" + PARAM_SECRET + "\"}");

        String text = parameters.toString();
        assertTrue(text.contains("appKey='app-key'"), text);
        assertTrue(text.contains("uri=/api/orders"), text);
        assertTrue(text.contains("signature='<redacted>'"), text);
        assertTrue(text.contains("parameters='<redacted>'"), text);
        assertFalse(text.contains(ACCEPTED_SIGNATURE), text);
        assertFalse(text.contains(QUERY_SECRET), text);
        assertFalse(text.contains(PARAM_SECRET), text);
        assertFalse(text.contains("frag"), text);
    }

    private String capturedLogs() {
        return appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
    }
}
