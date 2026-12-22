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

package org.apache.shenyu.admin.discovery.listener;

import org.apache.shenyu.common.dto.DiscoverySyncData;

import java.util.Map;

/**
 * Data changed listener.
 */
public interface DataChangedEventListener {

    /**
     * when data changed, fire this event.
     *
     * @param event data changed event
     */
    void onChange(DiscoveryDataChangedEvent event);

    /**
     * addListener.
     *
     * @param discoverySyncData discoverySyncData
     * @return whether the selector is new to this listener
     */
    boolean addListener(DiscoverySyncData discoverySyncData);

    /**
     * Give a selector that joined this listener the instances that were reported before it joined.
     *
     * @param joined the selector that joined
     * @return the values of these instances by url
     */
    Map<String, String> syncJoinedSelector(DiscoverySyncData joined);

    /**
     * Apply the changes that the watch reported while the selector joined and its upstreams were not committed yet.
     * Call it without a transaction: the watch waits until it returns.
     *
     * @param joined the selector that joined
     * @param replayed the result of {@link #syncJoinedSelector(DiscoverySyncData)}
     */
    void reconcileJoinedSelector(DiscoverySyncData joined, Map<String, String> replayed);

    /**
     * Stop serving a selector.
     *
     * @param selectorId the selector id
     * @param discoveryHandlerId the discovery handler id
     * @return whether other selectors are still served
     */
    boolean removeListener(String selectorId, String discoveryHandlerId);
}
