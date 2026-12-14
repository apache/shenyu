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

package org.apache.shenyu.e2e.testcase.springcloud;

import org.apache.shenyu.e2e.client.WaitDataSync;
import org.apache.shenyu.e2e.client.admin.AdminClient;
import org.apache.shenyu.e2e.client.gateway.GatewayClient;
import org.apache.shenyu.e2e.engine.annotation.ShenYuScenario;
import org.apache.shenyu.e2e.engine.annotation.ShenYuTest;
import org.apache.shenyu.e2e.engine.scenario.function.ConfigSyncHelper;
import org.apache.shenyu.e2e.engine.scenario.specification.CaseSpec;
import org.apache.shenyu.e2e.enums.ServiceTypeEnum;
import org.apache.shenyu.e2e.model.Plugin;
import org.apache.shenyu.e2e.model.data.BindingData;
import org.apache.shenyu.e2e.model.data.Condition;
import org.junit.jupiter.api.BeforeEach;

import java.time.Duration;
import java.util.List;

import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newConditions;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newDivideRuleHandle;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newRuleBuilder;
import static org.apache.shenyu.e2e.template.ResourceDataTemplate.newSelectorBuilder;
import static org.awaitility.Awaitility.await;
import static org.hamcrest.Matchers.equalTo;

/**
 * Testing spring-cloud plugin.
 */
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
public class SpringCloudPluginTest {
    
    @BeforeEach
    public void setup(final AdminClient adminClient, final GatewayClient gatewayClient) throws Exception {
        adminClient.login();
        final String name = "springcloud-fixture";
        final var conditions = newConditions(Condition.ParamType.URI, Condition.Operator.PATH_PATTERN, "/springcloud/**");
        final var selector = adminClient.create(newSelectorBuilder(name, Plugin.DIVIDE).conditionList(conditions).build());
        final var rule = newRuleBuilder(name).conditionList(conditions).handle(newDivideRuleHandle()).build();
        rule.setSelectorId(selector.getId());
        final String ruleId = adminClient.create(rule).getId();
        final BindingData binding = new BindingData();
        binding.setName(name);
        binding.setSelectorId(selector.getId());
        binding.setPluginName(Plugin.DIVIDE.getAlias());
        binding.setType("http");
        binding.setListenerNode("springCloud-test");
        binding.setHandler("{}");
        final BindingData.Discovery discovery = new BindingData.Discovery();
        discovery.setDiscoveryType("eureka");
        discovery.setServerList("http://shenyu-examples-eureka:8761/eureka/");
        discovery.setProps("{}");
        binding.setDiscovery(discovery);
        adminClient.bindingData(binding);
        ConfigSyncHelper.awaitCreated(gatewayClient, List.of(selector.getId()), List.of(ruleId));
        WaitDataSync.waitGatewayPluginUse(gatewayClient, "org.apache.shenyu.plugin.divide.DividePlugin");
        waitForRegisteredRoute(gatewayClient);
    }

    static void waitForRegisteredRoute(final GatewayClient gatewayClient) {
        // Selector/rule synchronization can complete before Eureka publishes the upstream.
        await().alias("Spring Cloud discovery upstream routes through the gateway")
                .atMost(Duration.ofSeconds(90))
                .pollInterval(Duration.ofMillis(200))
                .untilAsserted(() -> gatewayClient.getHttpRequesterSupplier().get()
                        .get("/springcloud/order/path/123/hahah")
                        .then().statusCode(200)
                        .body("id", equalTo("123"))
                        .body("name", equalTo("hello world spring cloud restful: hahah")));
    }

    @ShenYuScenario(provider = SpringCloudPluginCases.class)
    void testSpringCloud(final GatewayClient gateway, final CaseSpec spec) {
        spec.getVerifiers().forEach(verifier -> verifier.verify(gateway.getHttpRequesterSupplier().get()));
    }
}

