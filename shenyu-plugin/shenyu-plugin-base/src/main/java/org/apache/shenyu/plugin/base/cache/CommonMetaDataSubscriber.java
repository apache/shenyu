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

package org.apache.shenyu.plugin.base.cache;

import org.apache.commons.collections4.MapUtils;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.stream.Collectors;

/**
 * The type common meta data subscriber.
 */
public class CommonMetaDataSubscriber implements MetaDataSubscriber {

    private static final Logger LOG = LoggerFactory.getLogger(CommonMetaDataSubscriber.class);

    private final Map<String, MetaDataHandler> handlerMap;

    // The global cache subscriber can run first. Keep the identities actually delivered to our handlers.
    private final ConcurrentMap<String, MetaData> subscribedById = new ConcurrentHashMap<>();

    /**
     * Instantiates a new Common meta data subscriber.
     *
     * @param metaDataHandlerList the plugin data handler list
     */
    public CommonMetaDataSubscriber(final List<MetaDataHandler> metaDataHandlerList) {
        this.handlerMap = metaDataHandlerList.stream().collect(Collectors.toConcurrentMap(MetaDataHandler::rpcType, e -> e));
    }

    @Override
    public void onSubscribe(final MetaData metaData) {
        MetaDataHandler handler = handlerMap.get(metaData.getRpcType());
        if (Objects.isNull(handler)) {
            return;
        }
        LOG.info("subscribe metaData: {}", JsonUtils.toJson(metaData));
        handler.handle(metaData);
        if (Objects.nonNull(metaData.getId())) {
            subscribedById.put(metaData.getId(), metaData);
        }
    }

    @Override
    public void unSubscribe(final MetaData metaData) {
        MetaData previous = findSubscribed(metaData);
        MetaData removed = Objects.nonNull(previous) ? previous : metaData;
        if (Objects.isNull(removed.getRpcType())) {
            return;
        }
        MetaDataHandler handler = handlerMap.get(removed.getRpcType());
        if (Objects.nonNull(handler)) {
            LOG.info("unSubscribe metaData: {}", JsonUtils.toJson(removed));
            handler.remove(removed);
            if (Objects.nonNull(previous)) {
                subscribedById.remove(previous.getId(), previous);
            }
        }
    }

    private MetaData findSubscribed(final MetaData event) {
        if (Objects.nonNull(event.getId())) {
            MetaData candidate = subscribedById.get(event.getId());
            return Objects.nonNull(candidate) && matchesType(event, candidate) ? candidate : null;
        }
        // Match the stored path exactly. Request routing would also match wildcard patterns.
        if (Objects.isNull(event.getPath())) {
            return null;
        }
        return subscribedById.values().stream()
                .filter(candidate -> event.getPath().equals(candidate.getPath()) && matchesType(event, candidate))
                .findFirst().orElse(null);
    }

    private boolean matchesType(final MetaData event, final MetaData candidate) {
        return Objects.isNull(event.getRpcType()) || event.getRpcType().equals(candidate.getRpcType());
    }

    @Override
    public void refresh() {
        if (MapUtils.isEmpty(handlerMap)) {
            return;
        }
        LOG.info("start refresh metadata");
        subscribedById.clear();
        handlerMap.forEach((k, v) -> v.refresh());
    }
}
