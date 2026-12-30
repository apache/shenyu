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

package org.apache.shenyu.admin.mode.standalone;

import jakarta.annotation.Resource;
import org.apache.shenyu.admin.mode.ShenyuRunningModeService;
import org.apache.shenyu.admin.scale.scaler.ScaleLifecycleService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.admin.service.manager.LoadServiceDocEntry;

public class ShenyuStandaloneService implements ShenyuRunningModeService {
    
    private final UpstreamCheckService upstreamCheckService;
    
    private final LoadServiceDocEntry loadServiceDocEntry;

    private final InstanceCheckService instanceCheckService;

    @Resource
    private DiscoveryService discoveryService;

    private final ScaleLifecycleService scaleLifecycleService;
    
    public ShenyuStandaloneService(final UpstreamCheckService upstreamCheckService,
                                   final LoadServiceDocEntry loadServiceDocEntry,
                                   final InstanceCheckService instanceCheckService,
                                   final ScaleLifecycleService scaleLifecycleService) {
        this.upstreamCheckService = upstreamCheckService;
        this.loadServiceDocEntry = loadServiceDocEntry;
        this.instanceCheckService = instanceCheckService;
        this.scaleLifecycleService = scaleLifecycleService;
    }
    
    @Override
    public void start(final String host, final int port, final String contextPath) {
        // start upstream check task
        upstreamCheckService.setup();

        instanceCheckService.setup();

        scaleLifecycleService.start();

        discoveryService.startEurekaDiscovery(false);

        // load api
        loadServiceDocEntry.loadApiDocument();
    }
    
    @Override
    public void shutdown() {
        discoveryService.stopEurekaDiscovery();
        upstreamCheckService.close();
        instanceCheckService.close();
        scaleLifecycleService.stop();
    }
}
