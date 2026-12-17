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

package org.apache.shenyu.plugin.jwt.strategy;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import io.jsonwebtoken.Jwts;
import io.jsonwebtoken.security.Keys;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.slf4j.LoggerFactory;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.Date;
import java.util.Map;

/**
 * Test case for {@link DefaultJwtPayloadParseStrategy}.
 */
public final class DefaultJwtPayloadParseStrategyTest {

    private static final String LONG_SECRET = "shenyu-test-shenyu-test-shenyu-test";

    private static final String SHORT_SECRET = "key";

    private static final String UTF8_SECRET = "神禹-jwt-测试密钥-神禹-jwt-测试密钥";

    /** Exactly 32 bytes, the 256-bit minimum for HMAC-SHA. */
    private static final String MIN_LENGTH_SECRET = "0123456789abcdef0123456789abcdef";

    private static final String BELOW_MIN_LENGTH_SECRET = MIN_LENGTH_SECRET.substring(1);

    private static final String DISTINCTIVE_WEAK_SECRET = "S3cr3t-XYZ";

    private static final int REQUESTS = 3;

    private static final String CLAIM_USER_ID = "userId";

    private static final int USER_ID = 1;

    private static final long TOKEN_TTL_MILLIS = 60_000L;

    private final DefaultJwtPayloadParseStrategy strategy = new DefaultJwtPayloadParseStrategy();

    @Test
    public void testParseWithShortSecretReturnsNullWithoutThrowing() {
        final String token = signToken(LONG_SECRET);
        final Map<String, Object> payload = Assertions.assertDoesNotThrow(() -> strategy.parse(SHORT_SECRET, token));
        Assertions.assertNull(payload);
    }

    @Test
    public void testParseWithValidSecretReturnsPayload() {
        final String token = signToken(LONG_SECRET);
        final Map<String, Object> payload = strategy.parse(LONG_SECRET, token);
        Assertions.assertNotNull(payload);
        Assertions.assertEquals(USER_ID, payload.get(CLAIM_USER_ID));
    }

    @Test
    public void testParseWithUtf8SecretReturnsPayload() {
        final String token = signToken(UTF8_SECRET);
        final Map<String, Object> payload = strategy.parse(UTF8_SECRET, token);
        Assertions.assertNotNull(payload);
        Assertions.assertEquals(USER_ID, payload.get(CLAIM_USER_ID));
    }

    @Test
    public void testParseWithKeyOneByteBelowMinimumReturnsNull() {
        final String token = signToken(MIN_LENGTH_SECRET);
        final Map<String, Object> payload = Assertions.assertDoesNotThrow(() -> strategy.parse(BELOW_MIN_LENGTH_SECRET, token));
        Assertions.assertNull(payload);
    }

    @Test
    public void testParseWithKeyAtMinimumReturnsPayload() {
        final String token = signToken(MIN_LENGTH_SECRET);
        final Map<String, Object> payload = strategy.parse(MIN_LENGTH_SECRET, token);
        Assertions.assertNotNull(payload);
        Assertions.assertEquals(USER_ID, payload.get(CLAIM_USER_ID));
    }

    @Test
    public void testParseWithWeakKeyLogsNothingPerRequest() {
        final String token = signToken(LONG_SECRET);
        // the root logger also receives what jjwt or any other package logs, so a per-request log from anywhere fails the test
        final Logger logger = (Logger) LoggerFactory.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME);
        final Level previousLevel = logger.getLevel();
        final ListAppender<ILoggingEvent> events = new ListAppender<>();
        events.start();
        logger.addAppender(events);
        logger.setLevel(Level.TRACE);
        try {
            for (int request = 0; request < REQUESTS; request++) {
                Assertions.assertNull(Assertions.assertDoesNotThrow(() -> strategy.parse(DISTINCTIVE_WEAK_SECRET, token)));
            }
            Assertions.assertEquals(Collections.emptyList(), events.list);
        } finally {
            logger.detachAppender(events);
            logger.setLevel(previousLevel);
        }
    }

    private String signToken(final String secretKey) {
        return Jwts.builder()
                .claims(Collections.singletonMap(CLAIM_USER_ID, USER_ID))
                .expiration(new Date(System.currentTimeMillis() + TOKEN_TTL_MILLIS))
                .signWith(Keys.hmacShaKeyFor(secretKey.getBytes(StandardCharsets.UTF_8)))
                .compact();
    }
}
