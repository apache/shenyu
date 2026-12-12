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
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.stream.Collectors;

/**
 * The type common meta data subscriber.
 */
public class CommonMetaDataSubscriber implements MetaDataSubscriber {

    private static final Logger LOG = LoggerFactory.getLogger(CommonMetaDataSubscriber.class);

    private final Map<String, MetaDataHandler> handlerMap;

    /**
     * The metadata that was subscribed, by id and by path. Node sync removes a record by its id only and path sync
     * by its path only, so a removal names no handler and lacks what the handler needs to clean up. The record that
     * was subscribed has both.
     */
    private final ConcurrentMap<String, MetaData> subscribedById = new ConcurrentHashMap<>();

    private final ConcurrentMap<String, MetaData> subscribedByPath = new ConcurrentHashMap<>();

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
        remember(metaData);
        handlerOf(metaData).ifPresentOrElse(handler -> {
            LOG.info("subscribe metaData: {}", JsonUtils.toJson(metaData));
            handler.handle(metaData);
        }, () -> LOG.warn("subscribe metaData without a handler for its RPC type: {}", JsonUtils.toJson(metaData)));
    }

    @Override
    public void unSubscribe(final MetaData metaData) {
        MetaData removed = removalOf(metaData);
        forget(removed);
        handlerOf(removed).ifPresentOrElse(handler -> {
            LOG.info("unSubscribe metaData: {}", JsonUtils.toJson(metaData));
            handler.remove(removed);
        }, () -> LOG.debug("unSubscribe metaData without a subscribed record or a handler for its RPC type: {}", JsonUtils.toJson(metaData)));
    }

    /**
     * Resolve the handler registered for the RPC type of the record. Node and path sync publish metadata removals
     * that carry only an id or only a path, and the handler map is a concurrent map, which rejects a null key.
     *
     * @param metaData metadata record
     * @return the handler of the record, or empty when the record has no handler
     */
    private Optional<MetaDataHandler> handlerOf(final MetaData metaData) {
        return Optional.ofNullable(metaData.getRpcType()).map(handlerMap::get);
    }

    /**
     * The record a removal stands for. A removal that carries an RPC type is complete. One that carries only an id
     * or only a path stands for the record that was subscribed with it, which has the RPC type and the rest, for
     * example the path and id a Dubbo or gRPC reference is cached under. When no such record is known, the removal
     * is used as it is.
     *
     * @param metaData the record of the removal
     * @return the record to remove
     */
    private MetaData removalOf(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getRpcType())) {
            return metaData;
        }
        MetaData subscribed = StringUtils.isBlank(metaData.getId()) ? null : subscribedById.get(metaData.getId());
        if (Objects.isNull(subscribed) && StringUtils.isNotBlank(metaData.getPath())) {
            subscribed = subscribedByPath.get(metaData.getPath());
        }
        return Objects.isNull(subscribed) ? metaData : subscribed;
    }

    private void remember(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getId())) {
            subscribedById.put(metaData.getId(), metaData);
        }
        if (StringUtils.isNotBlank(metaData.getPath())) {
            subscribedByPath.put(metaData.getPath(), metaData);
        }
    }

    private void forget(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getId())) {
            subscribedById.remove(metaData.getId());
        }
        if (StringUtils.isNotBlank(metaData.getPath())) {
            subscribedByPath.remove(metaData.getPath());
        }
    }

    @Override
    public void refresh() {
        if (MapUtils.isEmpty(handlerMap)) {
            return;
        }
        LOG.info("start refresh metadata");
        handlerMap.forEach((k, v) -> v.refresh());
    }
}
