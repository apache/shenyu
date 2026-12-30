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

package org.apache.shenyu.client.core.register;

import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.spi.Join;

import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;

/**
 * Test double for {@link ShenyuInstanceRegisterRepository} loaded through the ShenYu SPI.
 */
@Join(isSingleton = false)
public class StubInstanceRegisterRepository implements ShenyuInstanceRegisterRepository {

    private static final List<RegisterConfig> CONFIGS = new CopyOnWriteArrayList<>();

    private static final List<InstanceEntity> INSTANCES = new CopyOnWriteArrayList<>();

    static void reset() {
        CONFIGS.clear();
        INSTANCES.clear();
    }

    static List<RegisterConfig> configs() {
        return CONFIGS;
    }

    static List<InstanceEntity> instances() {
        return INSTANCES;
    }

    @Override
    public void init(final RegisterConfig config) {
        CONFIGS.add(config);
    }

    @Override
    public void persistInstance(final InstanceEntity instance) {
        INSTANCES.add(instance);
    }

    @Override
    public void close() {
    }
}
