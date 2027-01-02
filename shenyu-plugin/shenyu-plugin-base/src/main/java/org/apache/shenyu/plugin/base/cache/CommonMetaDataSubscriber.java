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
        retirePreviousRpcType(metaData);
        remember(metaData);
        handlerOf(metaData).ifPresentOrElse(handler -> {
            LOG.info("subscribe metaData: {}", JsonUtils.toJson(metaData));
            handler.handle(metaData);
        }, () -> LOG.warn("subscribe metaData without a handler for its RPC type: {}", JsonUtils.toJson(metaData)));
    }

    @Override
    public void unSubscribe(final MetaData metaData) {
        MetaData subscribed = subscribedRecordOf(metaData);
        MetaData removed = Objects.isNull(subscribed) ? metaData : subscribed;
        if (Objects.nonNull(subscribed) && !ownsPath(subscribed)) {
            // The handlers keep one record per path, the one subscribed last, and removed the path with it when it
            // was gone. The removal of another record under that path must not reach them: it would remove what they
            // keep for the record that is subscribed last.
            LOG.info("unSubscribe metaData of a record that is no longer the one subscribed under its path: {}", JsonUtils.toJson(metaData));
        } else {
            handlerOf(removed).ifPresentOrElse(handler -> {
                LOG.info("unSubscribe metaData: {}", JsonUtils.toJson(metaData));
                handler.remove(removed);
            }, () -> LOG.debug("unSubscribe metaData without a subscribed record or a handler for its RPC type: {}", JsonUtils.toJson(metaData)));
        }
        // The record is forgotten after its handler removed it, so that a removal which failed inside the handler
        // can be retried by the id or the path alone.
        forget(removed);
    }

    /**
     * Whether a record is still the one that was subscribed under its path last. The handlers keep one record per
     * path, so the removal of a record that another record replaced under the same path must not reach them: it would
     * remove what they keep for that other record, as its Dubbo reference.
     *
     * @param metaData the subscribed record that a removal stands for
     * @return true when the path of the record is blank or still maps to the record
     */
    private boolean ownsPath(final MetaData metaData) {
        return StringUtils.isBlank(metaData.getPath()) || subscribedByPath.get(metaData.getPath()) == metaData;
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
     * The subscribed record that a removal stands for, or null. A removal that carries an RPC type is complete and
     * stands for no other record. One that carries only an id or only a path stands for the record that was subscribed
     * with it, which has the RPC type and the rest, for example the path and id a Dubbo or gRPC reference is cached
     * under.
     *
     * @param metaData the record of the removal
     * @return the subscribed record of the removal, or null when the removal is complete or names no subscribed record
     */
    private MetaData subscribedRecordOf(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getRpcType())) {
            return null;
        }
        MetaData subscribed = StringUtils.isBlank(metaData.getId()) ? null : subscribedById.get(metaData.getId());
        if (Objects.isNull(subscribed) && StringUtils.isNotBlank(metaData.getPath())) {
            subscribed = subscribedByPath.get(metaData.getPath());
        }
        return subscribed;
    }

    private void remember(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getId())) {
            subscribedById.put(metaData.getId(), metaData);
        }
        if (StringUtils.isNotBlank(metaData.getPath())) {
            subscribedByPath.put(metaData.getPath(), metaData);
        }
    }

    /**
     * Forget a record that was removed. An entry is dropped only while it still maps to that record: its id or its
     * path can have been subscribed again by another record since, and the entry of that record stays.
     *
     * @param metaData the record that was removed
     */
    private void forget(final MetaData metaData) {
        if (StringUtils.isNotBlank(metaData.getId())) {
            subscribedById.computeIfPresent(metaData.getId(), (id, subscribed) -> isSameRecord(subscribed, metaData) ? null : subscribed);
        }
        if (StringUtils.isNotBlank(metaData.getPath())) {
            subscribedByPath.computeIfPresent(metaData.getPath(), (path, subscribed) -> isSameRecord(subscribed, metaData) ? null : subscribed);
        }
    }

    /**
     * Retire any previously subscribed record under the same id or path whose RPC type differs from the incoming
     * subscription. When a transport delivers only the replacement update (for example after event coalescing or a
     * reconnect refresh), the new handler never sees the old protocol's registration.
     *
     * @param metaData the incoming subscription
     */
    private void retirePreviousRpcType(final MetaData metaData) {
        if (StringUtils.isBlank(metaData.getRpcType())) {
            return;
        }
        MetaData previousById = StringUtils.isBlank(metaData.getId()) ? null : subscribedById.get(metaData.getId());
        MetaData previousByPath = StringUtils.isBlank(metaData.getPath()) ? null : subscribedByPath.get(metaData.getPath());
        if (hasDifferentRpcType(previousById, metaData)) {
            retire(previousById);
        }
        if (previousByPath != previousById && hasDifferentRpcType(previousByPath, metaData)) {
            retire(previousByPath);
        }
    }

    private void retire(final MetaData previous) {
        if (ownsPath(previous)) {
            handlerOf(previous).ifPresent(handler -> {
                LOG.info("retire previous metaData before RPC type change: {}", JsonUtils.toJson(previous));
                handler.remove(previous);
            });
        }
        forget(previous);
    }

    private static boolean hasDifferentRpcType(final MetaData previous, final MetaData current) {
        return Objects.nonNull(previous)
                && StringUtils.isNotBlank(previous.getRpcType())
                && !Objects.equals(previous.getRpcType(), current.getRpcType());
    }

    /**
     * Whether two records are the same subscription, which is the same id, the same path, and the same RPC type.
     *
     * @param first the first record
     * @param second the second record
     * @return true when both records have the same id, the same path, and the same RPC type
     */
    private static boolean isSameRecord(final MetaData first, final MetaData second) {
        return Objects.equals(first.getId(), second.getId())
                && Objects.equals(first.getPath(), second.getPath())
                && Objects.equals(first.getRpcType(), second.getRpcType());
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
