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

import com.google.common.collect.ImmutableMap;
import java.util.Set;
import okhttp3.HttpUrl;
import okhttp3.Response;
import okhttp3.ResponseBody;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.model.dto.ProxyGatewayDTO;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.vo.ShenyuDictVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.SandboxService;
import org.apache.shenyu.admin.service.ShenyuDictService;
import org.apache.shenyu.admin.utils.Assert;
import org.apache.shenyu.admin.utils.HttpUtils;
import org.apache.shenyu.admin.utils.ShenyuSignatureUtils;
import org.apache.shenyu.admin.utils.UploadUtils;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.common.utils.SignUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Service;
import org.springframework.util.StreamUtils;
import org.springframework.web.multipart.MultipartFile;
import org.springframework.web.util.UriComponents;
import org.springframework.web.util.UriComponentsBuilder;
import org.springframework.web.util.UriUtils;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.Base64;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * sandbox service.
 *
 * <p>Builds the sign headers for the sign version the target gateway verifies. The version is a
 * property of the deployment and cannot be detected from here, so the debug panel chooses it
 * via {@code signVersion}: blank or {@code 1.0.0} keeps the legacy header set (today's
 * behaviour), {@code 2.0.0} sends the {@code ShenYu-Authorization} token that
 * {@code VersionTwoExtractor} parses. The request body is never part of the signature: the
 * gateway includes it only when the rule enables {@code signRequestBody}, which defaults to
 * false, and the outgoing request (form body, query parameters, uploads, content type) stays
 * exactly what the caller configured.</p>
 */
@Service
public class SandboxServiceImpl implements SandboxService {

    /** DefaultExtractor.VERSION_2: the version header value that selects the v2 token parser. */
    private static final String SIGN_VERSION_TWO = "2.0.0";

    private static final Logger LOG = LoggerFactory.getLogger(SandboxServiceImpl.class);

    private static final HttpUtils HTTP_UTILS = new HttpUtils();

    private final AppAuthService appAuthService;

    private final ShenyuDictService shenyuDictService;

    public SandboxServiceImpl(final AppAuthService appAuthService, final ShenyuDictService shenyuDictService) {
        this.appAuthService = appAuthService;
        this.shenyuDictService = shenyuDictService;
    }

    @Override
    public void requestProxyGateway(final ProxyGatewayDTO proxyGatewayDTO, final HttpServletRequest request, final HttpServletResponse response) throws IOException {
        // Public request headers.
        Map<String, String> header = this.buildReqHeaders(proxyGatewayDTO);

        String appKey = proxyGatewayDTO.getAppKey();
        UriComponents uriComponents = parseHttpUrl(proxyGatewayDTO.getRequestUrl());
        String proxyHostPort = getHostPort(uriComponents);

        Set<String> permitHostPorts = getPermitHostPorts();
        if (!permitHostPorts.contains(proxyHostPort)) {
            LOG.error("Unsecure access, details: {}", proxyHostPort);
            throw new ShenyuException(proxyHostPort + " is not allowed.");
        }

        String sign = null;
        String signData = null;
        String timestamp = String.valueOf(Instant.now().toEpochMilli());

        // Public request parameters.
        Map<String, Object> reqParams = this.buildReqBizParams(proxyGatewayDTO);

        List<HttpUtils.UploadFile> files = this.uploadFiles(request);
        if (StringUtils.isNotEmpty(appKey)) {
            String secureKey = getSecureKey(appKey);
            Assert.notBlack(secureKey, Constants.SIGN_APP_KEY_IS_NOT_EXIST);
            SandboxSign sandboxSign = buildSandboxSign(proxyGatewayDTO.getSignVersion(), appKey, secureKey, timestamp,
                    buildSignTarget(uriComponents, reqParams, header, files,
                            HttpUtils.HTTPMethod.fromValue(proxyGatewayDTO.getHttpMethod())));
            header.putAll(sandboxSign.getHeaders());
            sign = sandboxSign.getSign();
            signData = sandboxSign.getSignData();
        }

        try (Response resp = HTTP_UTILS.requestCall(uriComponents.toUriString(), reqParams, header, HttpUtils.HTTPMethod.fromValue(proxyGatewayDTO.getHttpMethod()), files)) {
            ResponseBody body = resp.body();

            if (Objects.isNull(body)) {
                return;
            }
            if (StringUtils.isNotEmpty(appKey)) {
                response.addHeader("sandbox-beforesign", UriUtils.encode(signData, StandardCharsets.UTF_8));
                response.addHeader("sandbox-sign", UriUtils.encode(sign, StandardCharsets.UTF_8));
            }

            StreamUtils.copy(body.byteStream(), response.getOutputStream());
            response.flushBuffer();
        }
    }

    private Set<String> getPermitHostPorts() {
        List<ShenyuDictVO> dictVOList = shenyuDictService.list(AdminConstants.DICT_TYPE_API_DOC_ENV);
        Set<String> hostPorts = dictVOList.stream()
            .filter(ShenyuDictVO::getEnabled)
            .map(dictVO -> getHostPort(parseHttpUrl(dictVO.getDictValue())))
            .collect(Collectors.toSet());
        return hostPorts;
    }

    private UriComponents parseHttpUrl(final String httpUrl) {
        UriComponents uri = UriComponentsBuilder.fromUriString(httpUrl).build();
        if (Objects.isNull(uri.getHost()) || !("http".equalsIgnoreCase(uri.getScheme()) || "https".equalsIgnoreCase(uri.getScheme()))) {
            throw new IllegalArgumentException("Invalid HTTP URL");
        }
        return uri;
    }

    private String getHostPort(final UriComponents uriComponent) {
        return uriComponent.getHost() + ":" + org.apache.shenyu.common.utils.UriUtils.getActualPort(uriComponent.getScheme(), uriComponent.getPort());
    }

    private Map<String, String> buildReqHeaders(final ProxyGatewayDTO proxyGatewayDTO) {
        Map<String, String> reqHeaders = new HashMap<>();
        try {
            String reqJson = JsonUtils.toJson(proxyGatewayDTO.getHeaders());
            Map<String, String> reqMap = JsonUtils.jsonToMap(reqJson, String.class);
            LOG.info("Sandbox Request Headers. toMap={}", JsonUtils.toJson(reqMap));
            reqHeaders.putAll(reqMap);
        } catch (Exception e) {
            LOG.error("proxyGateway JsonUtils.toMap error={}", e.getMessage());
        }
        return reqHeaders;
    }

    private Map<String, Object> buildReqBizParams(final ProxyGatewayDTO proxyGatewayDTO) {
        Map<String, Object> reqParams = new HashMap<>();
        try {
            Map<String, Object> reqMap = JsonUtils.toMap(proxyGatewayDTO.getBizParam());
            LOG.info("sandbox Request Params. toMap={}", JsonUtils.toJson(reqMap));
            reqParams.putAll(reqMap);
        } catch (Exception e) {
            LOG.error("proxyGateway JsonUtils.toMap error={}", e.getMessage());
        }
        return reqParams;
    }

    private String getSecureKey(final String appKey) {
        AppAuthDO appAuthDO = appAuthService.findByAppKey(appKey);
        return Objects.nonNull(appAuthDO) ? appAuthDO.getAppSecret() : null;
    }

    private List<HttpUtils.UploadFile> uploadFiles(final HttpServletRequest request) {
        Collection<MultipartFile> uploadFiles = UploadUtils.getUploadFiles(request);
        return uploadFiles.stream()
            .map(multipartFile -> {
                try {
                    return new HttpUtils.UploadFile(multipartFile.getName(), multipartFile.getOriginalFilename(), multipartFile.getBytes());
                } catch (IOException e) {
                    LOG.error("upload file fail", e);
                    return null;
                }
            })
            .filter(Objects::nonNull)
            .collect(Collectors.toList());
    }

    static SandboxSign buildSandboxSign(final String signVersion, final String appKey, final String secureKey,
                                        final String timestamp, final SandboxSignTarget target) {
        if (StringUtils.isBlank(signVersion) || ShenyuSignatureUtils.VERSION.equals(signVersion)) {
            return buildVersionOneSign(appKey, secureKey, timestamp, target.path);
        }
        if (SIGN_VERSION_TWO.equals(signVersion)) {
            return buildVersionTwoSign(appKey, secureKey, timestamp, target.pathWithQuery);
        }
        throw new IllegalArgumentException("Unsupported sign version: " + signVersion + " (expected 1.0.0 or 2.0.0)");
    }

    /**
     * The URI material the sign versions hash: v1 signs the request path, v2 signs the
     * path-with-query of the URL {@code requestCall} actually sends. The dispatch happens
     * before the http method applies: uploads always POST to the url with the form in the
     * multipart body, a JSON Content-Type sends the bare url with the form as the JSON body,
     * and only the form-encoded GET/HEAD/OPTIONS branch appends the form map as query parameters —
     * {@code VersionTwoSignProvider} hashes the path-with-query of the received request, so
     * the target must match branch by branch.
     */
    private static SandboxSignTarget buildSignTarget(final UriComponents uriComponents, final Map<String, Object> reqParams,
                                                     final Map<String, String> header, final List<HttpUtils.UploadFile> files,
                                                     final HttpUtils.HTTPMethod httpMethod) {
        boolean formBecomesQuery = files.isEmpty()
                && !HttpUtils.isJsonRequest(header)
                && (httpMethod == HttpUtils.HTTPMethod.GET || httpMethod == HttpUtils.HTTPMethod.HEAD
                || httpMethod == HttpUtils.HTTPMethod.OPTIONS);
        HttpUrl effectiveUrl = HttpUtils.buildHttpUrl(uriComponents.toUriString(), formBecomesQuery ? reqParams : null);
        String pathWithQuery = StringUtils.isEmpty(effectiveUrl.encodedQuery())
                ? effectiveUrl.encodedPath()
                : effectiveUrl.encodedPath() + "?" + effectiveUrl.encodedQuery();
        return new SandboxSignTarget(uriComponents.getPath(), pathWithQuery);
    }

    private static SandboxSign buildVersionOneSign(final String appKey, final String secureKey,
                                                   final String timestamp, final String path) {
        String sign = ShenyuSignatureUtils.generateSign(ShenyuSignatureUtils.getSignContent(secureKey, timestamp, path));
        Map<String, String> headers = new HashMap<>();
        headers.put(Constants.TIMESTAMP, timestamp);
        headers.put(Constants.APP_KEY, appKey);
        headers.put("sign", sign);
        headers.put("version", ShenyuSignatureUtils.VERSION);
        String signData = "path" + path + "timestamp" + timestamp + "version" + ShenyuSignatureUtils.VERSION;
        return new SandboxSign(headers, signData, sign);
    }

    private static SandboxSign buildVersionTwoSign(final String appKey, final String secureKey,
                                                   final String timestamp, final String pathWithQuery) {
        String parameters = JsonUtils.toJson(ImmutableMap.of(
                "alg", SignUtils.SIGN_MD5,
                Constants.APP_KEY, appKey,
                Constants.TIMESTAMP, timestamp));
        String base64Parameters = Base64.getEncoder().encodeToString(parameters.getBytes(StandardCharsets.UTF_8));
        // mirrors VersionTwoSignProvider: parameters + the path-with-query of the request
        // as it is actually sent (HttpUtils appends the form map as query for GET/HEAD/OPTIONS)
        String signData = base64Parameters + pathWithQuery;
        String sign = SignUtils.sign(SignUtils.SIGN_MD5, secureKey, signData).toUpperCase();
        Map<String, String> headers = new HashMap<>();
        headers.put("version", SIGN_VERSION_TWO);
        headers.put(Constants.SHENYU_AUTHORIZATION, base64Parameters + "." + sign);
        return new SandboxSign(headers, signData, sign);
    }

    /**
     * Sign headers and sign material for one sign version.
     */
    static final class SandboxSign {

        private final Map<String, String> headers;

        private final String signData;

        private final String sign;

        SandboxSign(final Map<String, String> headers, final String signData, final String sign) {
            this.headers = headers;
            this.signData = signData;
            this.sign = sign;
        }

        Map<String, String> getHeaders() {
            return headers;
        }

        String getSignData() {
            return signData;
        }

        String getSign() {
            return sign;
        }
    }

    /**
     * The URI material each sign version hashes: v1 signs the request path, v2 signs the
     * path-with-query of the URL the client actually sends.
     */
    static final class SandboxSignTarget {

        private final String path;

        private final String pathWithQuery;

        SandboxSignTarget(final String path, final String pathWithQuery) {
            this.path = path;
            this.pathWithQuery = pathWithQuery;
        }
    }
}
