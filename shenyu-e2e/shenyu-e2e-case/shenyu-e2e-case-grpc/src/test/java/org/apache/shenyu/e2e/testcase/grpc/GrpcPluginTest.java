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

package org.apache.shenyu.e2e.testcase.grpc;

import org.apache.shenyu.e2e.client.WaitDataSync;
import org.apache.shenyu.e2e.client.admin.AdminClient;
import org.apache.shenyu.e2e.client.gateway.GatewayClient;
import org.apache.shenyu.e2e.constant.Constants;
import org.apache.shenyu.e2e.engine.annotation.ShenYuScenario;
import org.apache.shenyu.e2e.engine.annotation.ShenYuTest;
import org.apache.shenyu.e2e.engine.scenario.function.ConfigSyncHelper;
import org.apache.shenyu.e2e.engine.scenario.specification.CaseSpec;
import org.apache.shenyu.e2e.enums.ServiceTypeEnum;
import org.apache.shenyu.e2e.model.Plugin;
import org.apache.shenyu.e2e.model.data.BindingData;
import org.apache.shenyu.e2e.model.data.Condition;
import org.apache.shenyu.e2e.model.data.MetaData;
import org.junit.jupiter.api.BeforeAll;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newBindingData;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newConditions;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newRuleBuilder;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newSelectorBuilder;
import static org.awaitility.Awaitility.await;

@ShenYuTest(environments = {
        @ShenYuTest.Environment(
                serviceName = "shenyu-e2e-admin",
                service = @ShenYuTest.ServiceConfigure(moduleName = "shenyu-e2e",
                        baseUrl = "http://localhost:31095",
                        type = ServiceTypeEnum.SHENYU_ADMIN,
                        parameters = {
                                @ShenYuTest.Parameter(key = "username", value = "admin"),
                                @ShenYuTest.Parameter(key = "password", value = "123456")
                        }
                )
        ),
        @ShenYuTest.Environment(
                serviceName = "shenyu-e2e-gateway",
                service = @ShenYuTest.ServiceConfigure(moduleName = "shenyu-e2e",
                        baseUrl = "http://localhost:31195",
                        type = ServiceTypeEnum.SHENYU_GATEWAY
                )
        )
})
public class GrpcPluginTest {

    private static final Logger LOGGER = LoggerFactory.getLogger(GrpcPluginTest.class);

    @BeforeAll
    void setup(final AdminClient adminClient, final GatewayClient gatewayClient) throws Exception {

        adminClient.login();
        
        Map<String, String> reqBody = new HashMap<>();
        reqBody.put("pluginId", "15");
        reqBody.put("name", "grpc");
        reqBody.put("enabled", "true");
        reqBody.put("role", "Proxy");
        reqBody.put("sort", "310");
        reqBody.put("namespaceId", Constants.SYS_DEFAULT_NAMESPACE_NAMESPACE_ID);
        reqBody.put("config", "{\"multiSelectorHandle\":\"1\",\"multiRuleHandle\":\"0\",\"threadpool\":\"shared\"}");
        adminClient.changePluginStatus("1801816010882822151", reqBody);
        Map<String, Integer> plugins = gatewayClient.getPlugins();
        LOGGER.info("shenyu e2e plugin list ={}", plugins);
        WaitDataSync.waitGatewayPluginUse(gatewayClient, "org.apache.shenyu.plugin.grpc.GrpcPlugin");
        createEchoRoute(adminClient, gatewayClient);
    }

    private void createEchoRoute(final AdminClient admin, final GatewayClient gateway) throws Exception {
        final String name = "grpc-fixture";
        final String path = "/grpc/echo";
        final var conditions = newConditions(Condition.ParamType.URI, Condition.Operator.EQUAL, path);
        final var selector = admin.create(newSelectorBuilder(name, Plugin.GRPC).conditionList(conditions).build());
        final BindingData binding = newBindingData(name, Plugin.GRPC.getAlias(), "grpc-fixture:38080");
        binding.setSelectorId(selector.getId());
        binding.setType("grpc");
        binding.getDiscoveryUpstreams().get(0).setProtocol("grpc://");
        admin.bindingData(binding);
        final var rule = newRuleBuilder(name).conditionList(conditions).build();
        rule.setSelectorId(selector.getId());
        final String ruleId = admin.create(rule).getId();
        admin.createMetaData(MetaData.builder().appName(name).contextPath("/grpc").path(path).rpcType("grpc")
                .serviceName("echo.EchoService").methodName("echo").parameterTypes("echo.EchoRequest")
                .rpcExt("{\"timeout\":5000,\"methodType\":\"UNARY\"}").enabled(true).build());
        ConfigSyncHelper.awaitCreated(gateway, List.of(selector.getId()), List.of(ruleId));
        await().alias("gRPC echo metadata applied to the gateway").atMost(Duration.ofSeconds(30))
                .until(() -> gateway.getMetaDataCache().stream().anyMatch(metadata ->
                        path.equals(metadata.getPath())
                                && Plugin.GRPC.getAlias().equals(metadata.getRpcType())
                                && Constants.SYS_DEFAULT_NAMESPACE_NAMESPACE_ID.equals(metadata.getNamespaceId())
                                && Boolean.TRUE.equals(metadata.getEnabled())));
    }

    @ShenYuScenario(provider = GrpcPluginCases.class)
    void testGrpc(final GatewayClient gateway, final CaseSpec spec) {
        spec.getVerifiers().forEach(verifier -> verifier.verify(gateway.getHttpRequesterSupplier().get()));
    }
}
