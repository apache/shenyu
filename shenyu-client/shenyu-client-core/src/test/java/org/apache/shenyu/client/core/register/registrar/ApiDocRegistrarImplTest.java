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

package org.apache.shenyu.client.core.register.registrar;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;

import java.util.List;
import java.util.Map;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

public class ApiDocRegistrarImplTest {

    private final ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);

    private ApiDocRegistrarImpl dubboRegistrar;

    private ApiDocRegistrarImpl httpRegistrar;

    private ApiDocRegistrarImpl grpcRegistrar;

    @BeforeEach
    public void init() {
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            dubboRegistrar = new ApiDocRegistrarImpl(new DubboClientRegisterConfig());
            httpRegistrar = new ApiDocRegistrarImpl(new HttpClientRegisterConfig());
            grpcRegistrar = new ApiDocRegistrarImpl(new GrpcClientRegisterConfig());
        }
    }

    @Test
    void testGetDocumentForRpcType() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.DUBBO.getName(),
                TestDubboService.class.getName(),
                TestDubboService.class.getDeclaredConstructor().newInstance(),
                "dubboTestService");

        apiBean.addApiDefinition(TestDubboService.class.getMethod("findById", String.class), "/findById");

        String document = publish(dubboRegistrar, apiBean).getDocument();

        // RPC document should use requestParameters/responseParameters (not parameters/responseType)
        Map<String, Object> docMap = GsonUtils.getInstance().toObjectMap(document);
        assertThat("RPC document should contain requestParameters", docMap.containsKey("requestParameters"), is(true));
        assertThat("RPC document should contain responseParameters", docMap.containsKey("responseParameters"), is(true));
        assertThat("RPC document should NOT contain parameters (old field)", docMap.containsKey("parameters"), is(false));
        assertThat("RPC document should NOT contain responseType (old field)", docMap.containsKey("responseType"), is(false));
    }

    @Test
    void testGetDocumentForHttpType() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.HTTP.getName(),
                TestHttpService.class.getName(),
                TestHttpService.class.getDeclaredConstructor().newInstance(),
                "httpTestService");

        apiBean.addApiDefinition(TestHttpService.class.getMethod("findById", String.class), "/findById");

        String document = publish(httpRegistrar, apiBean).getDocument();

        // HTTP document should also use requestParameters/responseParameters
        Map<String, Object> docMap = GsonUtils.getInstance().toObjectMap(document);
        assertThat("HTTP document should contain requestParameters", docMap.containsKey("requestParameters"), is(true));
        assertThat("HTTP document should contain responseParameters", docMap.containsKey("responseParameters"), is(true));
        assertThat("HTTP document should NOT contain parameters (old field)", docMap.containsKey("parameters"), is(false));
        assertThat("HTTP document should NOT contain responseType (old field)", docMap.containsKey("responseType"), is(false));
    }

    @Test
    void testGetDocumentForGrpcType() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.GRPC.getName(),
                TestGrpcService.class.getName(),
                TestGrpcService.class.getDeclaredConstructor().newInstance(),
                "grpcTestService");

        apiBean.addApiDefinition(TestGrpcService.class.getMethod("findById", String.class), "/findById");

        String document = publish(grpcRegistrar, apiBean).getDocument();

        // gRPC document should use requestParameters/responseParameters
        Map<String, Object> docMap = GsonUtils.getInstance().toObjectMap(document);
        assertThat("gRPC document should contain requestParameters", docMap.containsKey("requestParameters"), is(true));
        assertThat("gRPC document should contain responseParameters", docMap.containsKey("responseParameters"), is(true));
        assertThat("gRPC document should NOT contain parameters (old field)", docMap.containsKey("parameters"), is(false));
        assertThat("gRPC document should NOT contain responseType (old field)", docMap.containsKey("responseType"), is(false));
    }

    @Test
    void testGetDocumentWithCustomDocument() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.DUBBO.getName(),
                TestDubboService.class.getName(),
                TestDubboService.class.getDeclaredConstructor().newInstance(),
                "dubboTestService");

        apiBean.addApiDefinition(TestDubboService.class.getMethod("findById", String.class), "/findById");

        // Set custom document via properties
        String customDoc = "{\"tags\":[\"custom\"],\"operationId\":\"/custom\"}";
        apiBean.getApiDefinitions().get(0).addProperties("document", customDoc);

        String document = publish(dubboRegistrar, apiBean).getDocument();

        // Should return the custom document as-is
        Map<String, Object> docMap = GsonUtils.getInstance().toObjectMap(document);
        assertThat("Should use custom document", docMap.containsKey("operationId"), is(true));
        assertThat(docMap.get("operationId"), is("/custom"));
    }

    @Test
    void testGetExtWithRpcExt() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.DUBBO.getName(),
                TestDubboService.class.getName(),
                TestDubboService.class.getDeclaredConstructor().newInstance(),
                "dubboTestService");

        apiBean.addApiDefinition(TestDubboService.class.getMethod("findById", String.class), "/findById");
        ApiBean.ApiDefinition apiDefinition = apiBean.getApiDefinitions().get(0);
        String rpcExt = "{\"group\":\"test-group\",\"version\":\"1.0.0\"}";
        apiDefinition.addProperties("rpcExt", rpcExt);

        String ext = publish(dubboRegistrar, apiBean).getExt();

        Map<String, Object> extMap = GsonUtils.getInstance().toObjectMap(ext);
        assertThat(extMap.get("rpcExt"), is(rpcExt));
    }

    @Test
    void testProduceAndConsumeReadTheKeysTheSpringMvcExtractorWrites() throws Exception {
        ApiBean apiBean = new ApiBean(RpcTypeEnum.HTTP.getName(),
                TestHttpService.class.getName(),
                TestHttpService.class.getDeclaredConstructor().newInstance(),
                "httpTestService");
        apiBean.addApiDefinition(TestHttpService.class.getMethod("findById", String.class), "/findById");
        ApiBean.ApiDefinition definition = apiBean.getApiDefinitions().get(0);
        // RequestMappingProcessor is the only writer of these properties and uses the plural keys
        definition.addProperties("produces", "application/json");
        definition.addProperties("consumes", "application/xml");

        ApiDocRegisterDTO doc = publish(httpRegistrar, apiBean);
        assertEquals("application/json", doc.getProduce());
        assertEquals("application/xml", doc.getConsume());
    }

    @Test
    void testSingleConfigurationStillServesCustomExtractor() throws Exception {
        ClientRegisterConfig http = new HttpClientRegisterConfig();
        ApiBean bean = new ApiBean("custom", "test", new TestHttpService(), "/service");
        bean.addApiDefinition(TestHttpService.class.getMethod("findById", String.class), "/find");
        bean.getApiDefinitions().get(0).addProperties("document", "{}");
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            ApiDocRegisterDTO doc = publish(new ApiDocRegistrarImpl(http, List.of(http)), bean);
            assertEquals("/http/service/find", doc.getApiPath());
            assertEquals("{}", doc.getDocument());

            new MateDataApiRegistrarImpl(http, List.of(http)).register(bean);
            ArgumentCaptor<MetaDataRegisterDTO> metadata = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
            verify(publisher).publishEvent(metadata.capture());
            assertEquals("custom", metadata.getValue().getRpcType());
            assertEquals("/http/service/find", metadata.getValue().getPath());
        }
    }

    @Test
    void testSeparateHttpConfigurationDoesNotEnableStandaloneFallback() throws Exception {
        ClientRegisterConfig primary = new HttpClientRegisterConfig();
        List<ClientRegisterConfig> configs = List.of(new HttpClientRegisterConfig());
        ApiBean grpc = new ApiBean("grpc", "test", new TestGrpcService(), "/service");
        grpc.addApiDefinition(TestGrpcService.class.getMethod("findById", String.class), "/find");
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            for (ApiRegistrar registrar : List.of(new ApiDocRegistrarImpl(primary, configs), new MateDataApiRegistrarImpl(primary, configs))) {
                IllegalStateException error = assertThrows(IllegalStateException.class, () -> registrar.register(grpc.copy()));
                assertEquals("API registration requires one client configuration for RPC type grpc", error.getMessage());
            }
        }
        verifyNoInteractions(publisher);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testMixedProtocolsRequireOneMatchingConfigurationBeforePublishing(final boolean duplicate) throws Exception {
        ClientRegisterConfig http = new HttpClientRegisterConfig();
        List<ClientRegisterConfig> configs = duplicate ? List.of(http, new GrpcClientRegisterConfig(), new GrpcClientRegisterConfig())
                : List.of(http, new DubboClientRegisterConfig());
        ApiBean grpc = new ApiBean("grpc", "test", new TestGrpcService(), "/service");
        grpc.addApiDefinition(TestGrpcService.class.getMethod("findById", String.class), "/find");
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            for (ApiRegistrar registrar : List.of(new ApiDocRegistrarImpl(http, configs), new MateDataApiRegistrarImpl(http, configs))) {
                IllegalStateException error = assertThrows(IllegalStateException.class, () -> registrar.register(grpc.copy()));
                assertEquals("API registration requires one client configuration for RPC type grpc", error.getMessage());
            }
        }
        verifyNoInteractions(publisher);
    }

    private ApiDocRegisterDTO publish(final ApiDocRegistrarImpl registrar, final ApiBean bean) {
        registrar.register(bean);
        ArgumentCaptor<ApiDocRegisterDTO> doc = ArgumentCaptor.forClass(ApiDocRegisterDTO.class);
        verify(publisher).publishEvent(doc.capture());
        return doc.getValue();
    }

    public static class TestDubboService {
        public Object findById(final String id) {
            return null;
        }
    }

    public static class TestHttpService {
        public Object findById(final String id) {
            return null;
        }
    }

    public static class TestGrpcService {
        public Object findById(final String id) {
            return null;
        }
    }

    static class DubboClientRegisterConfig implements ClientRegisterConfig {
        @Override
        public Integer getPort() {
            return 20880;
        }

        @Override
        public String getHost() {
            return "127.0.0.1";
        }

        @Override
        public String getAppName() {
            return "test-dubbo";
        }

        @Override
        public String getContextPath() {
            return "/dubbo";
        }

        @Override
        public String getIpAndPort() {
            return "127.0.0.1:20880";
        }

        @Override
        public Boolean getAddPrefixed() {
            return false;
        }

        @Override
        public RpcTypeEnum getRpcTypeEnum() {
            return RpcTypeEnum.DUBBO;
        }
    }

    static class HttpClientRegisterConfig implements ClientRegisterConfig {
        @Override
        public Integer getPort() {
            return 8080;
        }

        @Override
        public String getHost() {
            return "127.0.0.1";
        }

        @Override
        public String getAppName() {
            return "test-http";
        }

        @Override
        public String getContextPath() {
            return "/http";
        }

        @Override
        public String getIpAndPort() {
            return "127.0.0.1:8080";
        }

        @Override
        public Boolean getAddPrefixed() {
            return false;
        }

        @Override
        public RpcTypeEnum getRpcTypeEnum() {
            return RpcTypeEnum.HTTP;
        }
    }

    static class GrpcClientRegisterConfig implements ClientRegisterConfig {
        @Override
        public Integer getPort() {
            return 9090;
        }

        @Override
        public String getHost() {
            return "127.0.0.1";
        }

        @Override
        public String getAppName() {
            return "test-grpc";
        }

        @Override
        public String getContextPath() {
            return "/grpc";
        }

        @Override
        public String getIpAndPort() {
            return "127.0.0.1:9090";
        }

        @Override
        public Boolean getAddPrefixed() {
            return false;
        }

        @Override
        public RpcTypeEnum getRpcTypeEnum() {
            return RpcTypeEnum.GRPC;
        }
    }
}
