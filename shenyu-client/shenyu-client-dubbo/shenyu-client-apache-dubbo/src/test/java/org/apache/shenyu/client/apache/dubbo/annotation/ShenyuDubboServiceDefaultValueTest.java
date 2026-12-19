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

package org.apache.shenyu.client.apache.dubbo.annotation;

import org.apache.dubbo.config.annotation.DubboService;
import org.apache.dubbo.config.annotation.Service;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

public class ShenyuDubboServiceDefaultValueTest {

    @Test
    public void dubboServiceDefaultValue() {
        ShenyuDubboService shenyuDubboService = ShenyuDubboServiceTest.class.getAnnotation(ShenyuDubboService.class);
        DubboService dubboService = DubboServiceTest.class.getAnnotation(DubboService.class);

        Assertions.assertEquals(shenyuDubboService.interfaceClass(), dubboService.interfaceClass());
        Assertions.assertEquals(shenyuDubboService.interfaceName(), dubboService.interfaceName());
        Assertions.assertEquals(shenyuDubboService.version(), dubboService.version());
        Assertions.assertEquals(shenyuDubboService.group(), dubboService.group());
        Assertions.assertEquals(shenyuDubboService.dubboPath(), dubboService.path());
        Assertions.assertEquals(shenyuDubboService.export(), dubboService.export());
        Assertions.assertEquals(shenyuDubboService.token(), dubboService.token());
        Assertions.assertEquals(shenyuDubboService.deprecated(), dubboService.deprecated());
        Assertions.assertEquals(shenyuDubboService.dynamic(), dubboService.dynamic());
        Assertions.assertEquals(shenyuDubboService.accesslog(), dubboService.accesslog());
        Assertions.assertEquals(shenyuDubboService.executes(), dubboService.executes());
        Assertions.assertEquals(shenyuDubboService.register(), dubboService.register());
        Assertions.assertEquals(shenyuDubboService.weight(), dubboService.weight());
        Assertions.assertEquals(shenyuDubboService.document(), dubboService.document());
        Assertions.assertEquals(shenyuDubboService.delay(), dubboService.delay());
        Assertions.assertEquals(shenyuDubboService.local(), dubboService.local());
        Assertions.assertEquals(shenyuDubboService.stub(), dubboService.stub());
        Assertions.assertEquals(shenyuDubboService.cluster(), dubboService.cluster());
        Assertions.assertEquals(shenyuDubboService.proxy(), dubboService.proxy());
        Assertions.assertEquals(shenyuDubboService.connections(), dubboService.connections());
        Assertions.assertEquals(shenyuDubboService.callbacks(), dubboService.callbacks());
        Assertions.assertEquals(shenyuDubboService.onconnect(), dubboService.onconnect());
        Assertions.assertEquals(shenyuDubboService.ondisconnect(), dubboService.ondisconnect());
        Assertions.assertEquals(shenyuDubboService.owner(), dubboService.owner());
        Assertions.assertEquals(shenyuDubboService.layer(), dubboService.layer());
        Assertions.assertEquals(shenyuDubboService.retries(), dubboService.retries());
        Assertions.assertEquals(shenyuDubboService.loadbalance(), dubboService.loadbalance());
        Assertions.assertEquals(shenyuDubboService.async(), dubboService.async());
        Assertions.assertEquals(shenyuDubboService.actives(), dubboService.actives());
        Assertions.assertEquals(shenyuDubboService.sent(), dubboService.sent());
        Assertions.assertEquals(shenyuDubboService.mock(), dubboService.mock());
        Assertions.assertEquals(shenyuDubboService.validation(), dubboService.validation());
        Assertions.assertEquals(shenyuDubboService.timeout(), dubboService.timeout());
        Assertions.assertEquals(shenyuDubboService.cache(), dubboService.cache());
        Assertions.assertArrayEquals(shenyuDubboService.filter(), dubboService.filter());
        Assertions.assertArrayEquals(shenyuDubboService.listener(), dubboService.listener());
        Assertions.assertArrayEquals(shenyuDubboService.parameters(), dubboService.parameters());
        Assertions.assertEquals(shenyuDubboService.application(), dubboService.application());
        Assertions.assertEquals(shenyuDubboService.module(), dubboService.module());
        Assertions.assertEquals(shenyuDubboService.provider(), dubboService.provider());
        Assertions.assertArrayEquals(shenyuDubboService.protocol(), dubboService.protocol());
        Assertions.assertEquals(shenyuDubboService.monitor(), dubboService.monitor());
        Assertions.assertArrayEquals(shenyuDubboService.registry(), dubboService.registry());
        Assertions.assertEquals(shenyuDubboService.tag(), dubboService.tag());
        Assertions.assertArrayEquals(shenyuDubboService.methods(), dubboService.methods());
    }

    @Test
    public void serviceDefaultValue() {
        Service service = ServiceTest.class.getAnnotation(Service.class);
        ShenyuService shenyuService = ShenyuServiceTest.class.getAnnotation(ShenyuService.class);

        Assertions.assertEquals(shenyuService.interfaceClass(), service.interfaceClass());
        Assertions.assertEquals(shenyuService.interfaceName(), service.interfaceName());
        Assertions.assertEquals(shenyuService.version(), service.version());
        Assertions.assertEquals(shenyuService.group(), service.group());
        Assertions.assertEquals(shenyuService.dubboPath(), service.path());
        Assertions.assertEquals(shenyuService.export(), service.export());
        Assertions.assertEquals(shenyuService.token(), service.token());
        Assertions.assertEquals(shenyuService.deprecated(), service.deprecated());
        Assertions.assertEquals(shenyuService.dynamic(), service.dynamic());
        Assertions.assertEquals(shenyuService.accesslog(), service.accesslog());
        Assertions.assertEquals(shenyuService.executes(), service.executes());
        Assertions.assertEquals(shenyuService.register(), service.register());
        Assertions.assertEquals(shenyuService.weight(), service.weight());
        Assertions.assertEquals(shenyuService.document(), service.document());
        Assertions.assertEquals(shenyuService.delay(), service.delay());
        Assertions.assertEquals(shenyuService.local(), service.local());
        Assertions.assertEquals(shenyuService.stub(), service.stub());
        Assertions.assertEquals(shenyuService.cluster(), service.cluster());
        Assertions.assertEquals(shenyuService.proxy(), service.proxy());
        Assertions.assertEquals(shenyuService.connections(), service.connections());
        Assertions.assertEquals(shenyuService.callbacks(), service.callbacks());
        Assertions.assertEquals(shenyuService.onconnect(), service.onconnect());
        Assertions.assertEquals(shenyuService.ondisconnect(), service.ondisconnect());
        Assertions.assertEquals(shenyuService.owner(), service.owner());
        Assertions.assertEquals(shenyuService.layer(), service.layer());
        Assertions.assertEquals(shenyuService.retries(), service.retries());
        Assertions.assertEquals(shenyuService.loadbalance(), service.loadbalance());
        Assertions.assertEquals(shenyuService.async(), service.async());
        Assertions.assertEquals(shenyuService.actives(), service.actives());
        Assertions.assertEquals(shenyuService.sent(), service.sent());
        Assertions.assertEquals(shenyuService.mock(), service.mock());
        Assertions.assertEquals(shenyuService.validation(), service.validation());
        Assertions.assertEquals(shenyuService.timeout(), service.timeout());
        Assertions.assertEquals(shenyuService.cache(), service.cache());
        Assertions.assertArrayEquals(shenyuService.filter(), service.filter());
        Assertions.assertArrayEquals(shenyuService.listener(), service.listener());
        Assertions.assertArrayEquals(shenyuService.parameters(), service.parameters());
        Assertions.assertEquals(shenyuService.application(), service.application());
        Assertions.assertEquals(shenyuService.module(), service.module());
        Assertions.assertEquals(shenyuService.provider(), service.provider());
        Assertions.assertArrayEquals(shenyuService.protocol(), service.protocol());
        Assertions.assertEquals(shenyuService.monitor(), service.monitor());
        Assertions.assertArrayEquals(shenyuService.registry(), service.registry());
        Assertions.assertEquals(shenyuService.tag(), service.tag());
        Assertions.assertArrayEquals(shenyuService.methods(), service.methods());
    }

    @ShenyuDubboService
    private static class ShenyuDubboServiceTest {

    }

    @DubboService
    private static class DubboServiceTest {

    }

    @Service
    private static class ServiceTest {

    }

    @ShenyuService
    private static class ShenyuServiceTest {

    }
}
