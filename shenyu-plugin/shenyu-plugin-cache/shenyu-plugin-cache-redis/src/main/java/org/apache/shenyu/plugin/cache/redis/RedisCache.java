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

package org.apache.shenyu.plugin.cache.redis;

import org.apache.shenyu.infra.redis.RedisConfigProperties;
import org.apache.shenyu.infra.redis.RedisConnectionFactory;
import org.apache.shenyu.infra.redis.serializer.ShenyuRedisSerializationContext;
import org.apache.shenyu.plugin.cache.ICache;
import org.springframework.data.redis.connection.ReactiveRedisConnection;
import org.springframework.data.redis.connection.ReactiveRedisConnectionFactory;
import org.springframework.data.redis.connection.lettuce.LettuceConnectionFactory;
import org.springframework.data.redis.core.ReactiveRedisTemplate;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.Objects;

/**
 * RedisCache.
 */
public final class RedisCache implements ICache {

    private final ReactiveRedisTemplate<String, byte[]> redisTemplate;

    private final LettuceConnectionFactory factory;

    /**
     * Opening the shared connection blocks. One worker does it for all waiting commands, a failed attempt is repeated by the next command.
     */
    private final Mono<Boolean> connected;

    public RedisCache(final RedisConfigProperties redisConfigProperties) {
        factory = new RedisConnectionFactory(redisConfigProperties).getLettuceConnectionFactory();
        boolean prepared = false;
        try {
            redisTemplate = new ReactiveRedisTemplate<>(factory, ShenyuRedisSerializationContext.bytesSerializationContext());
            prepared = true;
        } finally {
            if (!prepared) {
                factory.destroy();
            }
        }
        final ReactiveRedisConnectionFactory connectionFactory = factory;
        connected = Mono.usingWhen(Mono.fromSupplier(connectionFactory::getReactiveConnection), connection -> Mono.just(Boolean.TRUE), ReactiveRedisConnection::closeLater)
                .subscribeOn(Schedulers.boundedElastic())
                .cache(ignored -> Duration.ofMillis(Long.MAX_VALUE), error -> Duration.ZERO, () -> Duration.ZERO);
    }

    /**
     * Cache the data with the key.
     * @param key the cache key
     * @param bytes the data
     * @param timeoutSeconds value valid time
     * @return success or not
     */
    @Override
    public Mono<Boolean> cacheData(final String key, final byte[] bytes, final long timeoutSeconds) {
        return connected.then(Mono.defer(() -> this.redisTemplate.opsForValue().set(key, bytes, Duration.ofSeconds(timeoutSeconds))));
    }

    /**
     * Check the cache is existed or not.
     * @param key the cache key
     * @return true exist
     */
    @Override
    public Mono<Boolean> isExist(final String key) {
        return connected.then(Mono.defer(() -> this.redisTemplate.hasKey(key)));
    }

    /**
     * Get data with the key.
     * @param key the cache key
     * @return the data
     */
    @Override
    public Mono<byte[]> getData(final String key) {
        return connected.then(Mono.defer(() -> this.redisTemplate.opsForValue().get(key)));
    }

    /**
     * Check the effective connection and credentials before admitting traffic to a leased candidate.
     * @param timeout maximum validation time
     */
    public void validate(final Duration timeout) {
        ReactiveRedisConnectionFactory connectionFactory = factory;
        String reply = Mono.usingWhen(Mono.fromSupplier(connectionFactory::getReactiveConnection), ReactiveRedisConnection::ping,
                ReactiveRedisConnection::closeLater).subscribeOn(Schedulers.boundedElastic()).block(timeout);
        if (!"PONG".equals(reply)) {
            throw new IllegalStateException("Redis candidate failed validation");
        }
    }

    /**
     * Dispose the owning factory and propagate failures so the lease pool can account for uncertain resources.
     */
    public void closeManaged() {
        factory.destroy();
    }

    /**
     * close the redis cache.
     */
    @Override
    public void close() {
        if (Objects.isNull(this.redisTemplate)) {
            return;
        }
        final ReactiveRedisConnectionFactory connectionFactory = this.redisTemplate.getConnectionFactory();
        try {
            ReactiveRedisConnection connection = connectionFactory.getReactiveConnection();
            connection.close();
            connection = connectionFactory.getReactiveClusterConnection();
            connection.close();
        } catch (Exception ignored) {
        }
        // the factory owns the connection pool and its threads, closing a connection does not release them
        RedisConnectionFactory.destroyQuietly(connectionFactory);
    }
}
