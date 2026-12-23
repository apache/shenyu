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

import io.jsonwebtoken.Jwt;
import io.jsonwebtoken.JwtParser;
import io.jsonwebtoken.JwtParserBuilder;
import io.jsonwebtoken.Jwts;
import io.jsonwebtoken.security.Keys;
import io.jsonwebtoken.security.WeakKeyException;
import org.apache.shenyu.plugin.jwt.exception.ThrowingFunction;
import org.apache.shenyu.spi.Join;

import javax.crypto.SecretKey;
import java.nio.charset.StandardCharsets;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

@Join
public class DefaultJwtPayloadParseStrategy implements JwtPayloadParseStrategy {

    /**
     * Derives the HMAC-SHA verification key from a configured secret. This is the one place that decides whether a
     * secret is long enough: jjwt rejects a key that is too short for every HMAC-SHA algorithm.
     *
     * @param secretKey the configured secret, read as UTF-8
     * @return the verification key, or empty when jjwt rejects the secret as too short
     */
    public static Optional<SecretKey> verificationKey(final String secretKey) {
        try {
            return Optional.of(Keys.hmacShaKeyFor(secretKey.getBytes(StandardCharsets.UTF_8)));
        } catch (WeakKeyException ignored) {
            // not logged here, where it would repeat for every request: the plugin data handler reports it once when the key is loaded
            return Optional.empty();
        }
    }

    @Override
    public Map<String, Object> parse(final String secretKey, final String authorization) {
        Optional<SecretKey> key = verificationKey(secretKey);
        if (key.isEmpty()) {
            // a rejected key never verifies a token, so the request fails authentication
            return null;
        }
        JwtParserBuilder jwtParserBuilder = Jwts.parser();
        jwtParserBuilder.verifyWith(key.get());
        JwtParser jwtParser = jwtParserBuilder.build();
        if (jwtParser.isSigned(authorization)) {
            Jwt jwt = ThrowingFunction.wrap(() -> jwtParser.parse(authorization));
            if (Objects.isNull(jwt)) {
                return null;
            }
            // a signed token whose payload is not a JSON claims set, as a nested token, authenticates nobody
            Object payload = jwt.getPayload();
            return payload instanceof Map<?, ?> ? (Map<String, Object>) payload : null;
        }
        return null;
    }
}
