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

package org.apache.shenyu.register.common.path;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Test cases for {@link RegisterPathConstants}.
 */
public final class RegisterPathConstantsTest {

    private static final String ROOT_PATH = "/shenyu/register";

    private static final String URI_ROOT_PATH = "/shenyu/register/uri";

    private static final String METADATA_ROOT_PATH = "/shenyu/register/metadata";

    @Test
    public void testPathConstants() {
        assertEquals(ROOT_PATH, RegisterPathConstants.ROOT_PATH);
        assertEquals(URI_ROOT_PATH, RegisterPathConstants.REGISTER_URI_INSTANCE_ROOT_PATH);
        assertEquals(METADATA_ROOT_PATH, RegisterPathConstants.REGISTER_METADATA_INSTANCE_ROOT_PATH);
        assertEquals("/shenyu/register/uri/*/*/*", RegisterPathConstants.REGISTER_URI_INSTANCE_PATH);
        assertEquals("/shenyu/register/metadata/*/*/*", RegisterPathConstants.REGISTER_METADATA_INSTANCE_PATH);
    }

    @Test
    public void testBuildMetaDataContextPathParent() {
        assertEquals("/shenyu/register/metadata/http", RegisterPathConstants.buildMetaDataContextPathParent("http"));
        assertEquals("/shenyu/register/metadata/dubbo", RegisterPathConstants.buildMetaDataContextPathParent("dubbo"));
    }

    @Test
    public void testBuildMetaDataParentPath() {
        assertEquals("/shenyu/register/metadata/http/context", RegisterPathConstants.buildMetaDataParentPath("http", "context"));
        assertEquals("/shenyu/register/metadata/http//context", RegisterPathConstants.buildMetaDataParentPath("http", "/context"));
    }

    @Test
    public void testBuildURIContextPathParent() {
        assertEquals("/shenyu/register/uri/http", RegisterPathConstants.buildURIContextPathParent("http"));
        assertEquals("/shenyu/register/uri/websocket", RegisterPathConstants.buildURIContextPathParent("websocket"));
    }

    @Test
    public void testBuildURIParentPath() {
        assertEquals("/shenyu/register/uri/http/context", RegisterPathConstants.buildURIParentPath("http", "context"));
        assertEquals("/shenyu/register/uri/http//context", RegisterPathConstants.buildURIParentPath("http", "/context"));
    }

    @Test
    public void testBuildInstanceParentPath() {
        assertEquals("/shenyu/register/instance", RegisterPathConstants.buildInstanceParentPath());
        assertEquals("/shenyu/register/shenyu-client", RegisterPathConstants.buildInstanceParentPath("shenyu-client"));
    }

    @Test
    public void testBuildRealNode() {
        assertEquals("/shenyu/register/uri/http/context/node", RegisterPathConstants.buildRealNode("/shenyu/register/uri/http/context", "node"));
        assertEquals("parent/child", RegisterPathConstants.buildRealNode("parent", "child"));
    }

    @Test
    public void testBuildServiceInstancePath() {
        assertEquals("shenyu.register.service.http", RegisterPathConstants.buildServiceInstancePath("http"));
        assertEquals("shenyu.register.service.dubbo", RegisterPathConstants.buildServiceInstancePath("dubbo"));
    }

    @Test
    public void testBuildServiceConfigPath() {
        assertEquals("shenyu.register.service.http.context", RegisterPathConstants.buildServiceConfigPath("http", "context"));
        assertEquals("shenyu.register.service.http..context", RegisterPathConstants.buildServiceConfigPath("http", "/context"));
    }

    @Test
    public void testBuildServiceConfigPathTrimsTrailingDot() {
        assertEquals("shenyu.register.service.http", RegisterPathConstants.buildServiceConfigPath("http", "*"));
        assertEquals("shenyu.register.service.http", RegisterPathConstants.buildServiceConfigPath("http", "**"));
        assertEquals("shenyu.register.service.http.context", RegisterPathConstants.buildServiceConfigPath("http", "context/**"));
        assertEquals("shenyu.register.service.http..context", RegisterPathConstants.buildServiceConfigPath("http", "/context/**"));
    }

    @Test
    public void testBuildNodeName() {
        assertEquals("service.method", RegisterPathConstants.buildNodeName("service", "method"));
        assertEquals("service.", RegisterPathConstants.buildNodeName("service", ""));
    }
}
