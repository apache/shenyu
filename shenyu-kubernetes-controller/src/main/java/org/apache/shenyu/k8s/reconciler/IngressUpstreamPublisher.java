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

package org.apache.shenyu.k8s.reconciler;

import io.kubernetes.client.openapi.models.V1Ingress;
import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.dto.convert.selector.WebSocketUpstream;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.common.IngressUtils;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Predicate;

/**
 * Publishes and refreshes Ingress selector upstream handles under the caller's Ingress lock.
 */
final class IngressUpstreamPublisher {

    private static final int DEFAULT_WEIGHT = 100;

    private static final int DEFAULT_WARMUP = 0;

    private static final String EMPTY_HANDLE = "[]";

    private static final String DEFAULT_HTTP_PROTOCOL = "http://";

    private static final String DEFAULT_WS_PROTOCOL = "ws://";

    private final ShenyuCacheRepository repository;

    private final IngressBackendResolver resolver;

    IngressUpstreamPublisher(final ShenyuCacheRepository repository, final IngressBackendResolver resolver) {
        this.repository = repository;
        this.resolver = resolver;
    }

    /**
     * Publish a selector: selectors without a backend binding are forwarded unchanged; bound
     * selectors resolve their live addresses and converge empty sets through
     * {@link ShenyuCacheRepository#saveSelectorWithoutUpstreams(SelectorData)}.
     *
     * @param selector selector to publish
     * @param binding backend binding, may be null
     * @param applied applied Ingress supplying namespace and protocol annotations
     */
    void publish(final SelectorData selector,
                 final IngressSelectorCache.SelectorBinding binding,
                 final V1Ingress applied) {
        if (Objects.isNull(binding) || Objects.isNull(binding.primary())) {
            repository.saveOrUpdateSelectorData(selector);
            return;
        }
        String namespace = Objects.requireNonNull(applied.getMetadata()).getNamespace();
        List<String> addresses = resolver.resolve(namespace, binding);
        if (addresses.isEmpty()) {
            repository.saveSelectorWithoutUpstreams(ShenyuCacheRepository.copySelectorWithHandle(selector, EMPTY_HANDLE));
            return;
        }
        String handle = buildUpstreamHandle(addresses, selector.getPluginName(), applied);
        repository.saveOrUpdateSelectorData(ShenyuCacheRepository.copySelectorWithHandle(selector, handle));
    }

    /**
     * Re-resolve matching bound selectors of an applied Ingress. Selectors that have already been
     * removed from the repository are skipped so stale refreshes never resurrect them.
     *
     * @param applied applied Ingress
     * @param routingPlugin routing plugin name ({@code divide} or {@code webSocket})
     * @param filter binding predicate selecting which selectors to refresh
     */
    void refresh(final V1Ingress applied,
                 final String routingPlugin,
                 final Predicate<IngressSelectorCache.SelectorBinding> filter) {
        if (Objects.isNull(applied) || Objects.isNull(applied.getMetadata())) {
            return;
        }
        String namespace = applied.getMetadata().getNamespace();
        String ingressName = applied.getMetadata().getName();
        Map<String, IngressSelectorCache.SelectorBinding> bindings =
                IngressSelectorCache.getInstance().getBindings(namespace, ingressName, routingPlugin);
        if (bindings.isEmpty()) {
            return;
        }
        for (Map.Entry<String, IngressSelectorCache.SelectorBinding> entry : bindings.entrySet()) {
            IngressSelectorCache.SelectorBinding binding = entry.getValue();
            if (!filter.test(binding)) {
                continue;
            }
            SelectorData current = repository.findSelectorData(routingPlugin, entry.getKey());
            if (Objects.isNull(current)) {
                continue;
            }
            publish(current, binding, applied);
        }
    }

    private static String buildUpstreamHandle(final List<String> addresses,
                                              final String pluginName,
                                              final V1Ingress ingress) {
        if (PluginEnum.WEB_SOCKET.getName().equals(pluginName)) {
            List<WebSocketUpstream> res = new ArrayList<>(addresses.size());
            for (String address : addresses) {
                res.add(WebSocketUpstream.builder()
                        .upstreamUrl(address)
                        .weight(DEFAULT_WEIGHT)
                        .protocol(DEFAULT_WS_PROTOCOL)
                        .warmup(DEFAULT_WARMUP)
                        .status(true)
                        .host("")
                        .build());
            }
            return GsonUtils.getInstance().toJson(res);
        }
        Map<String, String> annotations = Objects.isNull(ingress) || Objects.isNull(ingress.getMetadata())
                ? Collections.emptyMap() : MapUtils.emptyIfNull(ingress.getMetadata().getAnnotations());
        List<DivideUpstream> res = new ArrayList<>(addresses.size());
        for (int i = 0; i < addresses.size(); i++) {
            DivideUpstream upstream = new DivideUpstream();
            upstream.setUpstreamUrl(addresses.get(i));
            upstream.setWeight(DEFAULT_WEIGHT);
            upstream.setProtocol(IngressUtils.getUpstreamProtocol(annotations, i, DEFAULT_HTTP_PROTOCOL));
            upstream.setWarmup(DEFAULT_WARMUP);
            upstream.setStatus(true);
            upstream.setUpstreamHost("");
            res.add(upstream);
        }
        return GsonUtils.getInstance().toJson(res);
    }
}
