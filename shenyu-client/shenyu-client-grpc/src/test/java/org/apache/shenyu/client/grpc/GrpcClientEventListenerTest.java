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

package org.apache.shenyu.client.grpc;

import io.grpc.BindableService;
import io.grpc.MethodDescriptor.MethodType;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.grpc.common.annotation.ShenyuGrpcClient;
import org.apache.shenyu.client.grpc.common.dto.GrpcExt;
import org.apache.shenyu.client.grpc.json.JsonServerServiceInterceptor;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.lang.reflect.Method;
import java.util.Map;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;

class GrpcClientEventListenerTest {

    @Test
    void resolvesStreamingTypeByQualifiedMethodAndKeepsAnnotationTimeout() throws NoSuchMethodException {
        GrpcClientEventListener listener = listener();
        try (MockedStatic<JsonServerServiceInterceptor> interceptor = mockStatic(JsonServerServiceInterceptor.class)) {
            interceptor.when(JsonServerServiceInterceptor::getMethodTypeMap)
                    .thenReturn(Map.of("example.Events/watch", MethodType.SERVER_STREAMING, "other.Events/watch", MethodType.UNARY));
            GrpcExt watch = extension(listener, "watch");
            assertEquals(MethodType.SERVER_STREAMING, watch.getMethodType());
            assertEquals(1500, watch.getTimeout());
            assertNull(extension(listener, "lookup").getMethodType());
        }
    }

    private GrpcExt extension(final GrpcClientEventListener listener, final String name) throws NoSuchMethodException {
        Method method = Events.class.getDeclaredMethod(name);
        MetaDataRegisterDTO dto = listener.buildMetaDataDTO(mock(Events.class), method.getAnnotation(ShenyuGrpcClient.class),
                "/" + name, Events.class, method, "east");
        assertEquals(EventsGrpc.SERVICE_NAME, dto.getServiceName());
        return GsonUtils.getInstance().fromJson(dto.getRpcExt(), GrpcExt.class);
    }

    private GrpcClientEventListener listener() {
        Properties properties = new Properties();
        properties.setProperty("contextPath", "/events");
        properties.setProperty("ipAndPort", "127.0.0.1:9090");
        properties.setProperty("host", "127.0.0.1");
        properties.setProperty("port", "9090");
        ShenyuClientConfig.ClientPropertiesConfig grpc = new ShenyuClientConfig.ClientPropertiesConfig();
        grpc.setProps(properties);
        ShenyuClientConfig config = new ShenyuClientConfig();
        config.setClient(Map.of("grpc", grpc));
        try (MockedStatic<ShenyuClientRegisterEventPublisher> factory = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            factory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            return new GrpcClientEventListener(config, mock(ShenyuClientRegisterRepository.class));
        }
    }

    static final class EventsGrpc {

        public static final String SERVICE_NAME = "example.Events";

        abstract static class EventsImplBase implements BindableService {
        }
    }

    abstract static class Events extends EventsGrpc.EventsImplBase {

        @ShenyuGrpcClient(timeout = 1500)
        abstract void watch();

        @ShenyuGrpcClient
        abstract void lookup();
    }
}
