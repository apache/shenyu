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

package org.apache.shenyu.admin.disruptor.subscriber;

import com.google.common.collect.Lists;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterService;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.register.common.subsriber.ExecutorTypeSubscriber;
import org.apache.shenyu.register.common.type.DataType;

import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;

/**
 * The type Uri register executor subscriber.
 */
public class URIRegisterExecutorSubscriber implements ExecutorTypeSubscriber<URIRegisterDTO> {
    
    private final Map<String, ShenyuClientRegisterService> shenyuClientRegisterService;
    
    /**
     * Instantiates a new Uri register executor subscriber.
     *
     * @param shenyuClientRegisterService the shenyu client register service
     */
    public URIRegisterExecutorSubscriber(final Map<String, ShenyuClientRegisterService> shenyuClientRegisterService) {
        this.shenyuClientRegisterService = shenyuClientRegisterService;
    }
    
    @Override
    public DataType getType() {
        return DataType.URI;
    }
    
    @Override
    public void executor(final Collection<URIRegisterDTO> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            return;
        }
        final Map<String, List<URIRegisterDTO>> groupByRpcType = dataList.stream()
                .filter(data -> StringUtils.isNotBlank(data.getRpcType()))
                .collect(Collectors.groupingBy(URIRegisterDTO::getRpcType));
        for (Map.Entry<String, List<URIRegisterDTO>> entry : groupByRpcType.entrySet()) {
            final String rpcType = entry.getKey();
            Optional.ofNullable(shenyuClientRegisterService.get(rpcType))
                    .ifPresent(service -> {
                        final List<URIRegisterDTO> list = entry.getValue();
                        Map<String, List<URIRegisterDTO>> listMap = buildData(list);
                        listMap.forEach((selectorName, uriList) -> dispatchByNamespace(service, selectorName, uriList));
                    });
        }
    }

    private void dispatchByNamespace(final ShenyuClientRegisterService service, final String selectorName, final List<URIRegisterDTO> uriList) {
        Map<String, List<URIRegisterDTO>> groupByNamespace = uriList.stream()
                .filter(dto -> StringUtils.isNotBlank(dto.getNamespaceId()))
                .collect(Collectors.groupingBy(URIRegisterDTO::getNamespaceId));
        groupByNamespace.forEach((namespaceId, namespacedUris) -> {
            Map<EventType, List<URIRegisterDTO>> groupByEventType = namespacedUris.stream()
                    .collect(Collectors.groupingBy(dto -> Optional.ofNullable(dto.getEventType()).orElse(EventType.REGISTER)));
            List<URIRegisterDTO> register = groupByEventType.get(EventType.REGISTER);
            if (CollectionUtils.isNotEmpty(register)) {
                service.registerURI(selectorName, register, namespaceId);
            }
            List<URIRegisterDTO> heartbeat = groupByEventType.get(EventType.HEARTBEAT);
            if (CollectionUtils.isNotEmpty(heartbeat)) {
                service.heartbeat(selectorName, heartbeat, namespaceId);
            }
            List<URIRegisterDTO> offline = groupByEventType.get(EventType.OFFLINE);
            if (CollectionUtils.isNotEmpty(offline)) {
                service.offline(selectorName, offline, namespaceId);
            }
            List<URIRegisterDTO> deleted = groupByEventType.get(EventType.DELETED);
            if (CollectionUtils.isNotEmpty(deleted)) {
                service.offline(selectorName, deleted, namespaceId);
            }
            List<URIRegisterDTO> draining = groupByEventType.get(EventType.DRAINING);
            if (CollectionUtils.isNotEmpty(draining)) {
                service.draining(selectorName, draining, namespaceId);
            }
            List<URIRegisterDTO> notReady = groupByEventType.get(EventType.NOT_READY);
            if (CollectionUtils.isNotEmpty(notReady)) {
                service.notReady(selectorName, notReady, namespaceId);
            }
            List<URIRegisterDTO> ready = groupByEventType.get(EventType.READY);
            if (CollectionUtils.isNotEmpty(ready)) {
                service.ready(selectorName, ready, namespaceId);
            }
        });
    }
    
    private Map<String, List<URIRegisterDTO>> buildData(final Collection<URIRegisterDTO> dataList) {
        Map<String, List<URIRegisterDTO>> resultMap = new HashMap<>(8);
        for (URIRegisterDTO dto : dataList) {
            String contextPath = dto.getContextPath();
            String key = StringUtils.isNotEmpty(contextPath) ? contextPath : dto.getAppName();
            if (StringUtils.isNotEmpty(key)) {
                if (resultMap.containsKey(key)) {
                    List<URIRegisterDTO> existList = resultMap.get(key);
                    existList.add(dto);
                    resultMap.put(key, existList);
                } else {
                    resultMap.put(key, Lists.newArrayList(dto));
                }
            }
        }
        return resultMap;
    }
}
