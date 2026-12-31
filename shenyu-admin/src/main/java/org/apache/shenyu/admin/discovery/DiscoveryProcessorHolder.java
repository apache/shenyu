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

package org.apache.shenyu.admin.discovery;

import org.apache.commons.lang3.NotImplementedException;

public class DiscoveryProcessorHolder {

    private final AbstractDiscoveryProcessor defaultDiscoveryProcessor;

    private final DiscoveryProcessor localDiscoveryProcessor;

    private final APDiscoveryProcessor apDiscoveryProcessor;

    public DiscoveryProcessorHolder(final AbstractDiscoveryProcessor defaultDiscoveryProcessor,
                                    final DiscoveryProcessor localDiscoveryProcessor,
                                    final APDiscoveryProcessor apDiscoveryProcessor
    ) {
        this.defaultDiscoveryProcessor = defaultDiscoveryProcessor;
        this.localDiscoveryProcessor = localDiscoveryProcessor;
        this.apDiscoveryProcessor = apDiscoveryProcessor;
    }

    /**
     * Get the processor whose watchers follow Admin ownership.
     *
     * @return Eureka processor
     */
    public APDiscoveryProcessor getEurekaProcessor() {
        return apDiscoveryProcessor;
    }

    /**
     * Get the processor that owns the watchers of the registry modes other than Eureka.
     *
     * <p>Nacos, ZooKeeper and etcd share one processor, because they share one registry
     * client per type and one cache of the watched services.</p>
     *
     * @return the processor of the other registry modes
     */
    public AbstractDiscoveryProcessor getDefaultProcessor() {
        return defaultDiscoveryProcessor;
    }

    /**
     * Whether the mode keeps its subscriptions in a registry that this Admin owns.
     *
     * @param mode discovery mode
     * @return whether the mode can be restored after a restart
     */
    public static boolean isRestorable(final String mode) {
        return DiscoveryMode.EUREKA.name().equalsIgnoreCase(mode)
                || DiscoveryMode.NACOS.name().equalsIgnoreCase(mode)
                || DiscoveryMode.ZOOKEEPER.name().equalsIgnoreCase(mode)
                || DiscoveryMode.ETCD.name().equalsIgnoreCase(mode);
    }

    /**
     * chooseProcessor.
     *
     * @param mode mode
     * @return DiscoveryProcessor
     */
    public DiscoveryProcessor chooseProcessor(final String mode) {
        if (DiscoveryMode.LOCAL.name().equalsIgnoreCase(mode)) {
            return localDiscoveryProcessor;
        } else if (DiscoveryMode.ZOOKEEPER.name().equalsIgnoreCase(mode)) {
            return defaultDiscoveryProcessor;
        } else if (DiscoveryMode.ETCD.name().equalsIgnoreCase(mode)) {
            return defaultDiscoveryProcessor;
        } else if (DiscoveryMode.NACOS.name().equalsIgnoreCase(mode)) {
            return defaultDiscoveryProcessor;
        } else if (DiscoveryMode.EUREKA.name().equalsIgnoreCase(mode)) {
            return apDiscoveryProcessor;
        } else {
            throw new NotImplementedException("shenyu discovery mode current didn't support " + mode);
        }
    }

}
