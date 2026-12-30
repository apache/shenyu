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

package org.apache.shenyu.protocol.tcp.connection;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.loadbalancer.entity.LoadBalanceData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.factory.LoadBalancerFactory;
import org.apache.shenyu.protocol.tcp.UpstreamProvider;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.net.URI;
import java.net.URISyntaxException;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;


/**
 * ClientConnectionConfigProviderFactory.
 */
public class DefaultConnectionConfigProvider implements ClientConnectionConfigProvider {

    private static final Logger LOG = LoggerFactory.getLogger(DefaultConnectionConfigProvider.class);

    // 10 ms is the "warmupTime" that the dashboard, CommonUpstreamUtils and InstanceRegisterListener write for new upstreams.
    // UpstreamProps has the same default for its own "warmup" key, but keeps it private in shenyu-plugin-base, which this module does not depend on.
    // The 10-minute Constants.DEFAULT_WARMUP and Upstream.Builder default do not apply: they would ramp up the load-balancing weight
    // of an upstream without a usable warmupTime over its first 10 minutes, unlike one that carries the written 10.
    private static final int DEFAULT_WARMUP_MILLIS = 10;

    private static final String WARMUP_TIME_KEY = "warmupTime";

    private final String loadBalanceAlgorithm;

    private final String pluginSelectorName;

    public DefaultConnectionConfigProvider(final String loadBalanceAlgorithm, final String pluginSelectorName) {
        this.loadBalanceAlgorithm = loadBalanceAlgorithm;
        this.pluginSelectorName = pluginSelectorName;
    }

    @Override
    public URI getProxiedService(final String ip) {
        List<DiscoveryUpstreamData> configured = UpstreamProvider.getSingleton().provide(this.pluginSelectorName);
        List<Upstream> upstreamList = configured.stream().filter(dp -> open(dp.getStatus())).map(dp -> Upstream.builder()
                .url(dp.getUrl())
                .weight(dp.getWeight())
                .protocol(dp.getProtocol())
                .warmup(parseWarmup(dp.getProps()))
                .timestamp(dp.getDateCreated().getTime())
                .build()).collect(Collectors.toList());
        if (CollectionUtils.isEmpty(upstreamList)) {
            throw new ShenyuException(configured.isEmpty() ? "shenyu TcpProxy don't have any upstream"
                    : "shenyu TcpProxy don't have any open upstream, closed: " + configured.size());
        }
        LoadBalanceData data = new LoadBalanceData();
        data.setIp(ip);
        Upstream upstream = LoadBalancerFactory.selector(upstreamList, loadBalanceAlgorithm, data);
        return cover(upstream);
    }

    private URI cover(final Upstream upstream) {
        try {
            return new URI(upstream.getProtocol() + "://" + upstream.getUrl());
        } catch (URISyntaxException e) {
            LOG.error("Upstream url is wrong", e);
            throw new ShenyuException(e);
        }
    }

    /**
     * false close, true open.
     * @param status status  (0, healthy, 1 unhealthy)
     * @return openStatus false close, true open.
     */
    private boolean open(final int status) {
        return Objects.equals(status, 0);
    }

    private static int parseWarmup(final String props) {
        if (StringUtils.isBlank(props)) {
            return DEFAULT_WARMUP_MILLIS;
        }
        Map<String, Object> propsMap = JsonUtils.jsonToMap(props);
        if (Objects.isNull(propsMap)) {
            return DEFAULT_WARMUP_MILLIS;
        }
        Object warmup = propsMap.get(WARMUP_TIME_KEY);
        if (Objects.isNull(warmup)) {
            return DEFAULT_WARMUP_MILLIS;
        }
        // Convert with the shared mapper so the forms the former Integer-map parse accepted, such as " 3000 " and 3000.0, keep their value.
        Integer warmupMillis = JsonUtils.jsonToObject(JsonUtils.toJson(warmup), Integer.class);
        return Objects.isNull(warmupMillis) ? DEFAULT_WARMUP_MILLIS : warmupMillis;
    }

}
