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

import io.jsonwebtoken.Jwts;
import io.jsonwebtoken.security.Keys;
import io.jsonwebtoken.security.WeakKeyException;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.Date;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Unit tests for {@link DefaultJwtPayloadParseStrategy}.
 */
public final class DefaultJwtPayloadParseStrategyTest {

    private static final String SECRET = "shenyu-jwt-test-secret-key-at-least-32-bytes";

    private static final String OTHER_SECRET = "other-jwt-test-secret-key-at-least-32-bytes";

    private final DefaultJwtPayloadParseStrategy strategy = new DefaultJwtPayloadParseStrategy();

    @Test
    public void testParseValidSignedTokenReturnsClaims() {
        String token = Jwts.builder()
                .claims(Map.of("sub", "user-42", "role", "admin"))
                .expiration(new Date(System.currentTimeMillis() + 60_000L))
                .signWith(Keys.hmacShaKeyFor(SECRET.getBytes(StandardCharsets.UTF_8)))
                .compact();

        Map<String, Object> claims = strategy.parse(SECRET, token);

        assertNotNull(claims);
        assertEquals("user-42", claims.get("sub"));
        assertEquals("admin", claims.get("role"));
    }

    @Test
    public void testParseReturnsNullForUnsignedMismatchedOrMalformedTokens() {
        final String unsigned = Jwts.builder().claim("sub", "user-1").compact();
        final String wrongKeySigned = Jwts.builder()
                .claim("sub", "user-1")
                .signWith(Keys.hmacShaKeyFor(OTHER_SECRET.getBytes(StandardCharsets.UTF_8)))
                .compact();
        final String expired = Jwts.builder()
                .claim("sub", "user-1")
                .expiration(new Date(System.currentTimeMillis() - 60_000L))
                .signWith(Keys.hmacShaKeyFor(SECRET.getBytes(StandardCharsets.UTF_8)))
                .compact();

        assertNull(strategy.parse(SECRET, unsigned));
        assertNull(strategy.parse(SECRET, wrongKeySigned));
        assertNull(strategy.parse(SECRET, expired));
        assertNull(strategy.parse(SECRET, "not-a-jwt"));
    }

    @Test
    public void testParseThrowsWhenSecretKeyIsTooShort() {
        assertThrows(WeakKeyException.class, () -> strategy.parse("short-key", "a.b.c"));
    }
}
