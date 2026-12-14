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

package org.apache.shenyu.k8s.common;

import com.google.gson.JsonObject;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.auth.Authentication;
import okhttp3.Call;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.LinkedHashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link StatusMergePatch}.
 */
public final class StatusMergePatchTest {

    @Test
    @SuppressWarnings("unchecked")
    public void testPatchUsesApiClientPipelineWithMergePatchHeadersAndAuthNames() throws ApiException {
        ApiClient apiClient = mock(ApiClient.class);
        Map<String, Authentication> auths = new LinkedHashMap<>();
        auths.put("BearerToken", mock(Authentication.class));
        when(apiClient.getAuthentications()).thenReturn(auths);

        Call call = mock(Call.class);
        JsonObject body = new JsonObject();
        body.add("status", new JsonObject());
        String path = "/apis/gateway.networking.k8s.io/v1/namespaces/default/httproutes/demo/status";
        when(apiClient.buildCall(eq(path), eq("PATCH"), isNull(), isNull(), eq(body),
                any(Map.class), any(Map.class), isNull(), any(String[].class), isNull())).thenReturn(call);

        StatusMergePatch.patch(apiClient, path, body);

        ArgumentCaptor<Map<String, String>> headerCaptor = ArgumentCaptor.forClass(Map.class);
        ArgumentCaptor<Map<String, String>> cookieCaptor = ArgumentCaptor.forClass(Map.class);
        ArgumentCaptor<String[]> authCaptor = ArgumentCaptor.forClass(String[].class);
        verify(apiClient).buildCall(eq(path), eq("PATCH"), isNull(), isNull(), eq(body),
                headerCaptor.capture(), cookieCaptor.capture(), isNull(), authCaptor.capture(), isNull());
        assertEquals("application/json", headerCaptor.getValue().get("Accept"));
        assertEquals("application/merge-patch+json", headerCaptor.getValue().get("Content-Type"));
        assertNotNull(cookieCaptor.getValue());
        assertArrayEquals(new String[]{"BearerToken"}, authCaptor.getValue());
        verify(apiClient).execute(call);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testPatchPropagatesApiExceptionFromExecute() throws ApiException {
        ApiClient apiClient = mock(ApiClient.class);
        when(apiClient.getAuthentications()).thenReturn(Map.of());
        Call call = mock(Call.class);
        when(apiClient.buildCall(any(), any(), isNull(), isNull(), any(),
                any(Map.class), any(Map.class), isNull(), any(String[].class), isNull())).thenReturn(call);
        ApiException failure = new ApiException(409, "conflict");
        when(apiClient.execute(call)).thenThrow(failure);

        ApiException thrown = assertThrows(ApiException.class,
                () -> StatusMergePatch.patch(apiClient, "/status", new JsonObject()));
        assertSame(failure, thrown);
    }
}
