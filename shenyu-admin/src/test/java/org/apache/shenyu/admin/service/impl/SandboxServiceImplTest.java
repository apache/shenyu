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

package org.apache.shenyu.admin.service.impl;

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.sun.net.httpserver.HttpServer;
import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.Collections;
import java.util.List;
import java.util.stream.Stream;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

import org.apache.shenyu.admin.model.dto.ProxyGatewayDTO;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.vo.ShenyuDictVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.ShenyuDictService;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.common.utils.SignUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.LoggerFactory;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockMultipartFile;
import org.springframework.mock.web.MockMultipartHttpServletRequest;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.catchThrowable;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link SandboxServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
final class SandboxServiceImplTest {

    private static final String TEST_APP_KEY = "testAppKey";

    private static final String TEST_APP_SECRET = "testSecret123";

    @Mock
    private AppAuthService appAuthService;

    @Mock
    private ShenyuDictService shenyuDictService;

    @Test
    void requestProxyGatewayShouldCopyBody() throws IOException {
        RecordingServer server = startRecordingServer("proxied response");
        int port = server.port;
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);

        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(port)));

        try {
            MockHttpServletResponse response = new MockHttpServletResponse();
            sandboxService.requestProxyGateway(buildProxyGatewayDTO(port), new MockHttpServletRequest(), response);

            assertThat(response.getContentAsString()).isEqualTo("proxied response");
        } finally {
            server.stop();
        }
    }

    @Test
    void requestProxyGatewayShouldNotExposeAppSecretInBeforeSignHeader() throws IOException {
        RecordingServer server = startRecordingServer("proxied response");
        int port = server.port;
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);

        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(port)));

        when(appAuthService.findByAppKey(TEST_APP_KEY)).thenReturn(new AppAuthDO(TEST_APP_KEY, TEST_APP_SECRET, true, true, null, null, null, null));

        try {
            MockHttpServletResponse response = new MockHttpServletResponse();
            ProxyGatewayDTO dto = buildProxyGatewayDTO(port);
            dto.setAppKey(TEST_APP_KEY);
            sandboxService.requestProxyGateway(dto, new MockHttpServletRequest(), response);

            String beforesign = response.getHeader("sandbox-beforesign");
            assertThat(beforesign).doesNotContain(TEST_APP_SECRET);

            String sign = response.getHeader("sandbox-sign");
            assertThat(sign).isNotNull();
        } finally {
            server.stop();
        }
    }

    @Test
    void requestProxyGatewayShouldLogOnlyHostAndPortWhenRejected() {
        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(9195)));
        ListAppender<ILoggingEvent> appender = attachAppender();
        try {
            Throwable thrown = requestWithUrl("http://urlUser:urlPassword@untrusted.example:8080/urlPath?token=urlToken#urlFragment");

            assertThat(thrown).isInstanceOf(ShenyuException.class).hasMessage("untrusted.example:8080 is not allowed.");
            assertThat(formattedMessages(appender))
                    .contains("Unsecure access, details: untrusted.example:8080")
                    .noneMatch(this::containsUrlSecret);
        } finally {
            detachAppender(appender);
        }
    }

    @Test
    void requestProxyGatewayShouldNotExposeMalformedUrl() {
        ListAppender<ILoggingEvent> appender = attachAppender();
        try {
            Throwable thrown = requestWithUrl("http://urlUser:urlPassword/@untrusted.example/urlPath?token=urlToken");

            // ExceptionHandlers logs the stack trace, so the exception text must not carry the URL either.
            assertThat(thrown).isNotNull();
            assertThat(containsUrlSecret(thrown.toString())).isFalse();
            assertThat(thrown.getCause()).isNull();
            assertThat(formattedMessages(appender)).noneMatch(this::containsUrlSecret);
        } finally {
            detachAppender(appender);
        }
    }

    private boolean containsUrlSecret(final String text) {
        return Stream.of("urlUser", "urlPassword", "urlPath", "urlToken", "urlFragment").anyMatch(text::contains);
    }

    private Throwable requestWithUrl(final String requestUrl) {
        ProxyGatewayDTO dto = buildProxyGatewayDTO(0);
        dto.setRequestUrl(requestUrl);
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);
        return catchThrowable(() -> sandboxService.requestProxyGateway(dto, new MockHttpServletRequest(), new MockHttpServletResponse()));
    }

    private ListAppender<ILoggingEvent> attachAppender() {
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        ((Logger) LoggerFactory.getLogger(SandboxServiceImpl.class)).addAppender(appender);
        return appender;
    }

    private void detachAppender(final ListAppender<ILoggingEvent> appender) {
        ((Logger) LoggerFactory.getLogger(SandboxServiceImpl.class)).detachAppender(appender);
        appender.stop();
    }

    private List<String> formattedMessages(final ListAppender<ILoggingEvent> appender) {
        return appender.list.stream().map(ILoggingEvent::getFormattedMessage).toList();
    }

    @Test
    void requestProxyGatewayShouldSignV2OverTheUrlActuallySent() throws IOException {
        RecordingServer server = startRecordingServer("ok");
        int port = server.port;
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);

        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(port)));
        when(appAuthService.findByAppKey(TEST_APP_KEY)).thenReturn(new AppAuthDO(TEST_APP_KEY, TEST_APP_SECRET, true, true, null, null, null, null));

        try {
            ProxyGatewayDTO dto = buildProxyGatewayDTO(port);
            dto.setAppKey(TEST_APP_KEY);
            dto.setSignVersion("2.0.0");
            // GET: HttpUtils appends the form map as query parameters, so the signature
            // must cover requestUrl + these parameters, not the bare requestUrl
            Map<String, Object> bizParam = new HashMap<>();
            bizParam.put("status", "paid");
            dto.setBizParam(bizParam);

            sandboxService.requestProxyGateway(dto, new MockHttpServletRequest(), new MockHttpServletResponse());

            String authorization = server.headers.get(Constants.SHENYU_AUTHORIZATION.toLowerCase());
            assertThat(authorization).isNotNull();
            String[] tokenParts = authorization.split("\\.", -1);

            // the gateway recomputes the signature over the URI it actually received
            String receivedTarget = server.requestTarget;
            assertThat(receivedTarget).contains("status=paid");
            String expectedSignData = tokenParts[0] + receivedTarget;
            assertEquals(SignUtils.sign(SignUtils.SIGN_MD5, TEST_APP_SECRET, expectedSignData).toUpperCase(), tokenParts[1]);

            // the token header itself is the base64 JSON the extractor parses
            Map<String, Object> tokenHeader = JsonUtils.jsonToMap(
                    new String(Base64.getDecoder().decode(tokenParts[0]), StandardCharsets.UTF_8));
            assertEquals("MD5", tokenHeader.get("alg"));
            assertEquals(TEST_APP_KEY, tokenHeader.get("appKey"));
        } finally {
            server.stop();
        }
    }

    @Test
    void requestProxyGatewayShouldSignV2OverOwnUrlWhenJsonContentType() throws IOException {
        RecordingServer server = startRecordingServer("ok");
        int port = server.port;
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);

        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(port)));
        when(appAuthService.findByAppKey(TEST_APP_KEY)).thenReturn(new AppAuthDO(TEST_APP_KEY, TEST_APP_SECRET, true, true, null, null, null, null));

        try {
            ProxyGatewayDTO dto = buildProxyGatewayDTO(port);
            dto.setAppKey(TEST_APP_KEY);
            dto.setSignVersion("2.0.0");
            // requestJson sends the bare url with the form as the JSON body:
            // the form map must stay out of both the query string and the signature
            dto.setHeaders(Collections.singletonMap("Content-Type", "application/json"));
            Map<String, Object> bizParam = new HashMap<>();
            bizParam.put("status", "paid");
            dto.setBizParam(bizParam);

            sandboxService.requestProxyGateway(dto, new MockHttpServletRequest(), new MockHttpServletResponse());

            assertThat(server.requestTarget).isEqualTo("/proxy");
            assertSignatureMatchesReceivedTarget(server);
        } finally {
            server.stop();
        }
    }

    @Test
    void requestProxyGatewayShouldSignV2OverOwnUrlWhenUploadingFiles() throws IOException {
        RecordingServer server = startRecordingServer("ok");
        int port = server.port;
        SandboxServiceImpl sandboxService = new SandboxServiceImpl(appAuthService, shenyuDictService);

        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(port)));
        when(appAuthService.findByAppKey(TEST_APP_KEY)).thenReturn(new AppAuthDO(TEST_APP_KEY, TEST_APP_SECRET, true, true, null, null, null, null));

        try {
            ProxyGatewayDTO dto = buildProxyGatewayDTO(port);
            dto.setAppKey(TEST_APP_KEY);
            dto.setSignVersion("2.0.0");
            // requestFile always POSTs to buildHttpUrl(url): the form map goes to the
            // multipart body, so neither the query string nor the signature carries it
            Map<String, Object> bizParam = new HashMap<>();
            bizParam.put("status", "paid");
            dto.setBizParam(bizParam);

            MockMultipartHttpServletRequest multipartRequest = new MockMultipartHttpServletRequest();
            multipartRequest.setContentType("multipart/form-data");
            multipartRequest.addFile(new MockMultipartFile("file", "a.txt", "text/plain", "upload".getBytes(StandardCharsets.UTF_8)));

            sandboxService.requestProxyGateway(dto, multipartRequest, new MockHttpServletResponse());

            assertThat(server.requestTarget).isEqualTo("/proxy");
            assertSignatureMatchesReceivedTarget(server);
        } finally {
            server.stop();
        }
    }

    @ParameterizedTest
    @CsvSource({
        "PATCH, application/x-www-form-urlencoded, /proxy, status=paid",
        "PATCH, application/json, /proxy, '{\"status\":\"paid\"}'",
        "OPTIONS, application/x-www-form-urlencoded, /proxy?status=paid, ''",
        "OPTIONS, application/json, /proxy, ''"
    })
    void requestProxyGatewayShouldSendPatchAndOptions(final String method, final String contentType, final String target, final String body) throws IOException {
        RecordingServer server = startRecordingServer("ok");
        when(shenyuDictService.list(anyString())).thenReturn(Collections.singletonList(buildDict(server.port)));
        when(appAuthService.findByAppKey(TEST_APP_KEY)).thenReturn(new AppAuthDO(TEST_APP_KEY, TEST_APP_SECRET, true, true, null, null, null, null));
        ProxyGatewayDTO dto = buildProxyGatewayDTO(server.port);
        dto.setHttpMethod(method);
        dto.setHeaders(Collections.singletonMap("Content-Type", contentType));
        dto.setBizParam(Collections.singletonMap("status", "paid"));
        dto.setAppKey(TEST_APP_KEY);
        dto.setSignVersion("2.0.0");
        try {
            new SandboxServiceImpl(appAuthService, shenyuDictService).requestProxyGateway(dto, new MockHttpServletRequest(), new MockHttpServletResponse());

            assertEquals(method, server.method);
            assertEquals(target, server.requestTarget);
            assertEquals(body, server.body);
            assertSignatureMatchesReceivedTarget(server);
        } finally {
            server.stop();
        }
    }

    private void assertSignatureMatchesReceivedTarget(final RecordingServer server) {
        String authorization = server.headers.get(Constants.SHENYU_AUTHORIZATION.toLowerCase());
        assertThat(authorization).isNotNull();
        String[] tokenParts = authorization.split("\\.", -1);
        // the gateway recomputes the signature over the URI it actually received
        String expectedSignData = tokenParts[0] + server.requestTarget;
        assertEquals(SignUtils.sign(SignUtils.SIGN_MD5, TEST_APP_SECRET, expectedSignData).toUpperCase(), tokenParts[1]);
    }

    @Test
    void blankSignVersionKeepsLegacyHeaderSet() {
        SandboxServiceImpl.SandboxSign sign = SandboxServiceImpl.buildSandboxSign(
                null, TEST_APP_KEY, TEST_APP_SECRET, "1797938000000",
                new SandboxServiceImpl.SandboxSignTarget("/openapi/order", "/openapi/order"));

        assertEquals("1.0.0", sign.getHeaders().get("version"));
        assertEquals(TEST_APP_KEY, sign.getHeaders().get("appKey"));
        assertNull(sign.getHeaders().get(Constants.SHENYU_AUTHORIZATION));
    }

    @Test
    void versionTwoSignCoversTheSentUrlIncludingQuery() {
        SandboxServiceImpl.SandboxSign sign = SandboxServiceImpl.buildSandboxSign(
                "2.0.0", TEST_APP_KEY, TEST_APP_SECRET, "1797938000000",
                new SandboxServiceImpl.SandboxSignTarget("/openapi/order", "/openapi/order?status=paid&page=2"));

        String token = sign.getHeaders().get(Constants.SHENYU_AUTHORIZATION);
        String[] tokenParts = token.split("\\.", -1);
        String expectedSignData = tokenParts[0] + "/openapi/order?status=paid&page=2";
        assertEquals(expectedSignData, sign.getSignData());
        assertEquals(SignUtils.sign(SignUtils.SIGN_MD5, TEST_APP_SECRET, expectedSignData).toUpperCase(), tokenParts[1]);
    }

    @Test
    void unsupportedSignVersionIsRejected() {
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                () -> SandboxServiceImpl.buildSandboxSign("3.0.0", TEST_APP_KEY, TEST_APP_SECRET, "1797938000000",
                        new SandboxServiceImpl.SandboxSignTarget("/openapi/order", "/openapi/order")));
        assertTrue(error.getMessage().contains("3.0.0"));
    }

    private ProxyGatewayDTO buildProxyGatewayDTO(final int port) {
        ProxyGatewayDTO proxyGatewayDTO = new ProxyGatewayDTO();
        proxyGatewayDTO.setRequestUrl("http://localhost:" + port + "/proxy");
        proxyGatewayDTO.setHeaders(Collections.singletonMap("Content-Type", "application/x-www-form-urlencoded"));
        proxyGatewayDTO.setBizParam(Collections.emptyMap());
        return proxyGatewayDTO;
    }

    private ShenyuDictVO buildDict(final int port) {
        ShenyuDictVO dictVO = new ShenyuDictVO();
        dictVO.setDictValue("http://localhost:" + port);
        dictVO.setEnabled(Boolean.TRUE);
        return dictVO;
    }

    private RecordingServer startRecordingServer(final String content) throws IOException {
        byte[] responseBody = content.getBytes(StandardCharsets.UTF_8);
        HttpServer server = HttpServer.create(new InetSocketAddress(0), 0);
        RecordingServer recording = new RecordingServer(server.getAddress().getPort(), server);
        server.createContext("/proxy", exchange -> {
            recording.requestTarget = exchange.getRequestURI().toString();
            recording.method = exchange.getRequestMethod();
            recording.body = new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8);
            // header-name case is not stable across client/server stacks: record lowercase
            exchange.getRequestHeaders().forEach((name, values) -> recording.headers.put(name.toLowerCase(), String.join(",", values)));
            try {
                exchange.sendResponseHeaders(200, responseBody.length);
                try (OutputStream outputStream = exchange.getResponseBody()) {
                    outputStream.write(responseBody);
                }
            } finally {
                exchange.close();
            }
        });
        server.start();
        return recording;
    }

    private static final class RecordingServer {

        private final int port;

        private final HttpServer server;

        private final Map<String, String> headers = new ConcurrentHashMap<>();

        private volatile String requestTarget;

        private volatile String method;

        private volatile String body;

        RecordingServer(final int port, final HttpServer server) {
            this.port = port;
            this.server = server;
        }

        void stop() {
            server.stop(0);
        }
    }
}
