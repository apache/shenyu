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

package org.apache.shenyu.plugin.cache;

import com.google.gson.JsonObject;
import io.lettuce.core.RedisURI;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.convert.plugin.CacheResourceLeaseConfig;
import org.apache.shenyu.common.dto.convert.selector.CacheUpstream;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.HmacHexUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.infra.redis.RedisConfigProperties;
import org.apache.shenyu.plugin.base.lifecycle.ResourceIdentity;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Lease;
import org.apache.shenyu.plugin.cache.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.cache.cache.ResponseSingleFlight;
import org.apache.shenyu.plugin.cache.config.CacheConfig;
import org.apache.shenyu.plugin.cache.redis.RedisCache;
import org.apache.shenyu.plugin.cache.redis.RedisCacheBuilder;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.apache.shenyu.spi.ExtensionLoader;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.net.URI;
import java.time.Duration;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/** The namespace cache handler and plugin share this owner of the plugin-level Redis backend. */
public final class CacheResourceLeases implements AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(CacheResourceLeases.class);

    private static final String OWNER = "cache";

    private static final String WITHDRAWN = "withdrawn";

    private static final String REDIS = "redis";

    private static final String READ_TIMEOUT = "readTimeoutMillis";

    /** How long a new client may take to answer before it goes live. Independent of the read timeout of a request in {@link CacheConfig}. */
    private static final Duration VALIDATION_TIMEOUT = Duration.ofSeconds(3);

    private static final int DEFAULT_CLOSE_SECONDS = 5;

    private final String namespace;

    private final String fingerprintKey = UUID.randomUUID().toString();

    private final SharedResourcePool<Backend> pool;

    private final Supplier<ICacheBuilder> redisBuilder;

    private long revision;

    private String selected;

    private String preparing;

    private boolean closed;

    private boolean leasedMode;

    public CacheResourceLeases(final String namespace, final int maxResources, final Duration closeTimeout) {
        this(namespace, maxResources, closeTimeout, () -> ExtensionLoader.getExtensionLoader(ICacheBuilder.class).getJoin(REDIS));
    }

    CacheResourceLeases(final String namespace, final int maxResources, final Duration closeTimeout, final Supplier<ICacheBuilder> redisBuilder) {
        this.namespace = Objects.requireNonNull(namespace);
        this.redisBuilder = redisBuilder;
        pool = new SharedResourcePool<>(maxResources, closeTimeout, backend -> Mono.fromRunnable(backend.cache()::closeManaged));
    }

    /**
     * Shared backend owner for callers composing the default plugin and handler without Spring.
     * @return default namespace backend owner
     */
    public static CacheResourceLeases defaultInstance() {
        return DefaultOwner.INSTANCE;
    }

    /**
     * Process one synchronized plugin update. The revision also fences a change between leased and legacy backends.
     * @param data namespace plugin update
     */
    public void update(final PluginData data) {
        if (!accepts(data)) {
            return;
        }
        if (Objects.isNull(data) || Boolean.FALSE.equals(data.getEnabled())) {
            clear(begin(data));
            return;
        }
        // A configuration that cannot be parsed must not supersede a valid one that is still preparing.
        final CacheResourceLeaseConfig policy = CacheResourceLeaseConfig.parse(data.getConfig());
        CacheConfig config = GsonUtils.getInstance().fromJson(data.getConfig(), CacheConfig.class);
        long ticket = begin(data);
        if (ticket < 0 || Objects.isNull(config)) {
            return;
        }
        config.setConfig(data.getConfig());
        if (Objects.nonNull(policy)) {
            replace(ticket, data, policy, config);
        } else {
            replaceLegacy(ticket, config);
        }
    }

    /**
     * Remove the configuration and retire the backend after its already admitted operations.
     * @param data namespace plugin removal
     */
    public void remove(final PluginData data) {
        clear(begin(data));
    }

    /**
     * Retire a leased backend omitted from a complete snapshot of its namespace.
     * @param namespaceId authoritative snapshot namespace
     */
    public synchronized void removeAbsent(final String namespaceId) {
        if (!closed && namespace.equals(namespaceId) && (leasedMode || Objects.nonNull(preparing))) {
            clear(nextRevision());
        }
    }

    /**
     * Keep the published metadata usable until the incoming scoped configuration has been applied.
     * @param data current or incoming configuration in a snapshot
     * @return whether eager metadata clearing would bypass validation and activation
     */
    public synchronized boolean retainsPluginDuringRefresh(final PluginData data) {
        if (closed || Objects.isNull(data) || !namespace.equals(data.getNamespaceId())) {
            return false;
        }
        if (leasedMode || Objects.nonNull(preparing)) {
            return true;
        }
        if (Boolean.FALSE.equals(data.getEnabled())) {
            return false;
        }
        try {
            return Objects.nonNull(CacheResourceLeaseConfig.parse(data.getConfig()));
        } catch (IllegalArgumentException ignored) {
            // Actual application reports validation failures. Preserve the previously working row.
            return true;
        }
    }

    private synchronized long begin(final PluginData data) {
        return accepts(data) ? nextRevision() : -1;
    }

    private synchronized boolean accepts(final PluginData data) {
        String source = Objects.isNull(data) ? null : data.getNamespaceId();
        boolean scoped = leasedMode || Objects.nonNull(preparing);
        return !closed && (Objects.isNull(source) ? !scoped : namespace.equals(source));
    }

    private long nextRevision() {
        retire(preparing);
        preparing = null;
        return ++revision;
    }

    private synchronized void clear(final long ticket) {
        if (ticket != revision) {
            return;
        }
        retire(selected);
        selected = null;
        publish(null, null);
    }

    private void replace(final long ticket, final PluginData data, final CacheResourceLeaseConfig policy, final CacheConfig config) {
        if (!namespace.equals(data.getNamespaceId())) {
            throw new IllegalArgumentException("Leased Redis requires the gateway namespace");
        }
        ICacheBuilder builder = redisBuilder.get();
        if (!(builder instanceof RedisCacheBuilder)) {
            throw new IllegalArgumentException("Leased Redis requires an installed Redis cache builder");
        }
        ResourceIdentity identity = identity(data.getConfig(), policy, config, builder.getClass().getName());
        String owner = reserve(ticket, identity, policy.isRevokePrevious(), config);
        if (Objects.isNull(owner)) {
            return;
        }
        ResponseSingleFlight flight = singleFlight(config);
        try {
            pool.replace(owner, identity, () -> prepareBackend(builder, data.getConfig(), flight),
                    backend -> backend.cache().validate(VALIDATION_TIMEOUT));
            commit(ticket, owner, config);
        } finally {
            releaseCandidate(owner);
        }
    }

    private Backend prepareBackend(final ICacheBuilder builder, final String config, final ResponseSingleFlight flight) {
        ICache prepared = Objects.requireNonNull(builder.builderCache(config));
        if (prepared instanceof RedisCache redis) {
            return new Backend(redis, flight);
        }
        prepared.close();
        throw new IllegalStateException("Redis builder returned an unsupported leased backend");
    }

    private synchronized String reserve(final long ticket, final ResourceIdentity identity, final boolean revoke, final CacheConfig config) {
        if (ticket != revision) {
            return null;
        }
        if (Objects.nonNull(selected)) {
            ResourceIdentity previous = pool.activeIdentity(selected);
            if (identity.equals(previous)) {
                // the read timeout is no part of the identity, the next request uses the new one
                Singleton.INST.single(CacheConfig.class, config);
                return null;
            }
            if (revoke && Objects.nonNull(previous)) {
                pool.revoke(previous);
                selected = null;
            }
        }
        // A stale prepare owns only its own reservation; it cannot retire a subsequent update.
        preparing = OWNER + ticket;
        return preparing;
    }

    private synchronized void commit(final long ticket, final String owner, final CacheConfig config) {
        if (ticket == revision) {
            final String previous = selected;
            selected = owner;
            leasedMode = true;
            preparing = null;
            retire(previous);
            publish(config, null);
        }
    }

    private synchronized void releaseCandidate(final String owner) {
        if (owner.equals(preparing)) {
            preparing = null;
        }
        if (!owner.equals(selected)) {
            pool.retire(owner);
        }
    }

    private void replaceLegacy(final long ticket, final CacheConfig config) {
        synchronized (this) {
            if (ticket != revision) {
                return;
            }
            if (Objects.isNull(selected) && sameBackend(config, Singleton.INST.get(CacheConfig.class))) {
                Singleton.INST.single(CacheConfig.class, config);
                return;
            }
        }
        ICache next = ExtensionLoader.getExtensionLoader(ICacheBuilder.class).getJoin(config.getCacheType()).builderCache(config.getConfig());
        synchronized (this) {
            if (ticket != revision) {
                next.close();
                return;
            }
            retire(selected);
            selected = null;
            leasedMode = false;
            publish(config, next);
        }
    }

    private static boolean sameBackend(final CacheConfig config, final CacheConfig current) {
        return config.equals(current)
                || Objects.nonNull(current) && Objects.nonNull(current.getConfig()) && backendOptions(config).equals(backendOptions(current));
    }

    private static JsonObject backendOptions(final CacheConfig config) {
        JsonObject options = GsonUtils.getGson().fromJson(config.getConfig(), JsonObject.class);
        options.remove(READ_TIMEOUT);
        return options;
    }

    private void publish(final CacheConfig config, final ICache next) {
        final ICache previous = CacheUtils.getCache();
        if (Objects.isNull(config)) {
            Singleton.INST.remove(CacheConfig.class);
        } else {
            Singleton.INST.single(CacheConfig.class, config);
        }
        if (Objects.isNull(next)) {
            Singleton.INST.remove(ICache.class);
        } else {
            Singleton.INST.single(ICache.class, next);
        }
        Singleton.INST.single(ResponseSingleFlight.class, singleFlight(config));
        ApplicationConfigCache.getInstance().invalidateAll();
        if (Objects.nonNull(previous)) {
            previous.close();
        }
    }

    private ResponseSingleFlight singleFlight(final CacheConfig config) {
        if (Objects.isNull(config) || !config.isSingleFlightEnabled()) {
            return ResponseSingleFlight.disabled();
        }
        return new ResponseSingleFlight(config.getSingleFlightMaxKeys(), config.getSingleFlightMaxWaiters(),
                config.getSingleFlightWaitTimeoutMillis(), config.getSingleFlightFillTimeoutMillis(), config.getSingleFlightMaxResponseBytes());
    }

    private void retire(final String owner) {
        if (Objects.nonNull(owner)) {
            pool.retire(owner);
        }
    }

    /**
     * Whether this namespace currently has an active leased cache.
     * @return true for a published plugin-level Redis binding
     */
    public synchronized boolean isActive() {
        return Objects.nonNull(selected);
    }

    synchronized String selectedOwner(final CacheUpstream upstream) {
        if (Objects.nonNull(upstream) && StringUtils.isNotBlank(upstream.getUrl()) || !leasedMode) {
            return null;
        }
        // An explicitly revoked or disabled policy must not fall through to an unrelated global client.
        return Objects.isNull(selected) ? WITHDRAWN : selected;
    }

    Mono<Void> use(final String owner, final String selectorNamespace, final Function<Lease<Backend>, Mono<Void>> work, final Supplier<Mono<Void>> uncached) {
        if (WITHDRAWN.equals(owner) || !namespace.equals(selectorNamespace)) {
            return uncached.get();
        }
        return Mono.defer(() -> {
            AtomicBoolean admitted = new AtomicBoolean();
            return pool.use(owner, lease -> {
                admitted.set(true);
                return work.apply(lease);
            }).then().onErrorResume(SharedResourcePool.LifecycleException.class, error ->
                    !admitted.get() && error.reason() == SharedResourcePool.Reason.NO_ACTIVE ? uncached.get() : Mono.error(error));
        });
    }

    private ResourceIdentity identity(final String source, final CacheResourceLeaseConfig policy, final CacheConfig config, final String provider) {
        RedisConfigProperties redis = GsonUtils.getInstance().fromJson(source, RedisConfigProperties.class);
        redis.setUrl(Arrays.stream(redis.getUrl().split(";")).map(this::normalizeNode).collect(Collectors.joining(";")));
        JsonObject options = GsonUtils.getGson().toJsonTree(config).getAsJsonObject();
        options.remove("config");
        options.remove(READ_TIMEOUT);
        // A caller reusing a version with different actual credentials must still get a different client.
        String fingerprint = HmacHexUtils.hmacSha256Hex(fingerprintKey, GsonUtils.getInstance().toJson(List.of(redis, options)));
        ResourceIdentity.Security security = new ResourceIdentity.Security(policy.getSecurityScope(), "none", policy.getCredentialVersion());
        return new ResourceIdentity(namespace, provider, redis.getUrl(), security, fingerprint);
    }

    private String normalizeNode(final String node) {
        URI uri = URI.create("redis://" + node.trim());
        String host = uri.getHost();
        // An IPv6 zone is a local interface name and may be case sensitive.
        int zone = host.indexOf('%');
        String normalized = zone < 0 ? host.toLowerCase(Locale.ROOT) : host.substring(0, zone).toLowerCase(Locale.ROOT) + host.substring(zone);
        return normalized + ":" + (uri.getPort() < 0 ? RedisURI.DEFAULT_REDIS_PORT : uri.getPort());
    }

    /**
     * Revoke admitted operations and asynchronously close owned SDK resources at gateway shutdown.
     * @return completion of bounded cleanup
     */
    public Mono<Void> shutdown() {
        return Mono.defer(() -> {
            synchronized (this) {
                closed = true;
                leasedMode = true;
                revision++;
                selected = null;
                preparing = null;
            }
            return pool.shutdown();
        });
    }

    @Override
    public void close() {
        if (Schedulers.isInNonBlockingThread()) {
            shutdown().subscribe(ignored -> { }, error -> LOG.warn("Could not confirm Redis cache shutdown"));
        } else {
            shutdown().block();
        }
    }

    record Backend(RedisCache cache, ResponseSingleFlight singleFlight) {
    }

    private static final class DefaultOwner {

        private static final CacheResourceLeases INSTANCE = new CacheResourceLeases(Constants.SYS_DEFAULT_NAMESPACE_ID, 2, Duration.ofSeconds(DEFAULT_CLOSE_SECONDS));
    }
}
