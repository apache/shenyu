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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.exception.ExceptionHandlers;
import org.apache.shenyu.admin.service.prompt.PromptRegistryService;
import org.apache.shenyu.admin.service.prompt.PromptRegistryService.Draft;
import org.apache.shenyu.admin.service.prompt.PromptRegistryService.Scope;
import org.apache.shenyu.admin.service.prompt.PromptRegistryStore;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shiro.authc.AuthenticationInfo;
import org.apache.shiro.authc.AuthenticationToken;
import org.apache.shiro.authz.AuthorizationInfo;
import org.apache.shiro.authz.SimpleAuthorizationInfo;
import org.apache.shiro.mgt.DefaultSecurityManager;
import org.apache.shiro.realm.AuthorizingRealm;
import org.apache.shiro.spring.security.interceptor.AuthorizationAttributeSourceAdvisor;
import org.apache.shiro.subject.PrincipalCollection;
import org.apache.shiro.subject.SimplePrincipalCollection;
import org.apache.shiro.subject.Subject;
import org.apache.shiro.util.ThreadContext;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.springframework.aop.framework.ProxyFactory;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.Map;
import java.util.Set;

import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.not;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.request;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.content;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

class PromptRegistryControllerAccessTest {

    private static final Scope SCOPE = new Scope("edge", "helpdesk", "support");

    private static final String BASE = "/prompt-registry/edge/helpdesk/support/";

    private final PromptRegistryService registry = mock(PromptRegistryService.class);

    private DefaultSecurityManager manager;

    @AfterEach
    void releaseSubject() {
        ThreadContext.unbindSubject();
        manager.destroy();
    }

    @ParameterizedTest
    @CsvSource({"GET,version/v1,edit", "PUT,draft,read", "POST,versions,publish", "POST,receipts,edit", "POST,releases,evaluate"})
    void actionPermissionIsCheckedBeforeCallingRegistry(final String method, final String endpoint, final String wrongGrant) throws Exception {
        String body = switch (endpoint) {
            case "draft" -> GsonUtils.getGson().toJson(draft());
            case "versions" -> "{\"version\":\"v1\",\"draftGeneration\":1,\"reason\":\"review\"}";
            case "receipts" -> "{}";
            case "releases" -> "{\"action\":\"WITHDRAW\",\"expectedGeneration\":1,\"operationId\":\"eebef014-56de-4341-93ad-a5ef596614a8\",\"reason\":\"withdraw\",\"target\":{}}";
            default -> "";
        };
        mvc(wrongGrant).perform(request(HttpMethod.valueOf(method), BASE + endpoint).contentType(MediaType.APPLICATION_JSON).content(body))
                .andExpect(jsonPath("$.code").value(CommonErrorCode.TOKEN_NO_PERMISSION));
        verifyNoInteractions(registry);
    }

    @Test
    void authorizedDraftBindsExactContentsAndPreservesConflictStatus() throws Exception {
        Draft input = draft();
        when(registry.draft(eq(SCOPE), any(Draft.class))).thenReturn(new PromptRegistryStore.Entry(1, "saved"))
                .thenThrow(PromptRegistryStore.conflict());
        MockMvc mvc = mvc("edit");
        String body = GsonUtils.getGson().toJson(input);
        mvc.perform(request(HttpMethod.PUT, BASE + "draft").contentType(MediaType.APPLICATION_JSON).content(body))
                .andExpect(status().isOk()).andExpect(jsonPath("$.data.generation").value(1));
        verify(registry).draft(SCOPE, input);
        mvc.perform(request(HttpMethod.PUT, BASE + "draft").contentType(MediaType.APPLICATION_JSON).content(body))
                .andExpect(status().isConflict());
    }

    @Test
    void malformedDraftIsRejectedWithoutEchoingTemplate() throws Exception {
        mvc("edit").perform(request(HttpMethod.PUT, BASE + "draft").contentType(MediaType.APPLICATION_JSON)
                .content("{\"definition\":{\"systemPrompt\":\"private test template\"}}"))
                .andExpect(status().isBadRequest())
                .andExpect(content().string(not(containsString("private test template"))));
        verifyNoInteractions(registry);
    }

    private Draft draft() {
        Map<String, String> pins = Map.of("tool_schema_version", "unused", "retriever_version", "unused", "index_version", "unused",
                "safety_policy_version", "safety-1", "eval_set_version", "eval-1");
        PromptManifest.Target target = new PromptManifest.Target("support", "family", Set.of("model-1"), pins, "a".repeat(64));
        return new Draft(0, new PromptManifest.Definition("Answer in ${locale}.", Map.of("locale", new PromptManifest.Variable("string", 32)), target));
    }

    private MockMvc mvc(final String permission) {
        AuthorizingRealm realm = new AuthorizingRealm() {
            @Override
            protected AuthorizationInfo doGetAuthorizationInfo(final PrincipalCollection principals) {
                SimpleAuthorizationInfo info = new SimpleAuthorizationInfo();
                info.addStringPermission("plugin:aiPromptRegistry:" + permission);
                return info;
            }

            @Override
            protected AuthenticationInfo doGetAuthenticationInfo(final AuthenticationToken token) {
                throw new UnsupportedOperationException();
            }
        };
        manager = new DefaultSecurityManager(realm);
        ThreadContext.bind(new Subject.Builder(manager).principals(new SimplePrincipalCollection("actor", realm.getName())).authenticated(true).buildSubject());
        AuthorizationAttributeSourceAdvisor permissions = new AuthorizationAttributeSourceAdvisor();
        permissions.setSecurityManager(manager);
        ProxyFactory factory = new ProxyFactory(new PromptRegistryController(registry));
        factory.setProxyTargetClass(true);
        factory.addAdvisor(permissions);
        return MockMvcBuilders.standaloneSetup(factory.getProxy()).setControllerAdvice(new ExceptionHandlers(new StaticMessageSource())).build();
    }
}
