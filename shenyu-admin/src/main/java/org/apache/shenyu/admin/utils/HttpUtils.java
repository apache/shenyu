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

package org.apache.shenyu.admin.utils;

import okhttp3.Cookie;
import okhttp3.ConnectionPool;
import okhttp3.Dns;
import okhttp3.CookieJar;
import okhttp3.FormBody;
import okhttp3.HttpUrl;
import okhttp3.MediaType;
import okhttp3.MultipartBody;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.RequestBody;
import okhttp3.Response;
import okhttp3.ResponseBody;
import okhttp3.internal.http.HttpMethod;
import okhttp3.logging.HttpLoggingInterceptor;
import okhttp3.logging.HttpLoggingInterceptor.Level;
import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.apache.http.HttpStatus;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.FilterInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.Serializable;
import java.net.Proxy;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;

/**
 * HTTP request tool, based on okhttp3.
 */
public class HttpUtils {

    private static final Logger LOG = LoggerFactory.getLogger(HttpUtils.class);

    private static final MediaType MEDIA_TYPE_JSON = MediaType.parse("application/json; charset=utf-8");

    private static final int READ_BUFFER_SIZE = 8192;

    private volatile Map<String, List<Cookie>> cookieStore = new ConcurrentHashMap<>();

    private OkHttpClient httpClient;

    /**
     * HttpUtils.
     */
    public HttpUtils() {
        this(new HttpToolConfig());
    }

    /**
     * HttpUtils.
     *
     * @param httpToolConfig httpToolConfig
     */
    public HttpUtils(final HttpToolConfig httpToolConfig) {
        this.initHttpClient(httpToolConfig);
    }

    /**
     * buildRequestBuilder.
     *
     * @param url    url
     * @param form   form
     * @param method method
     * @return Request
     */
    public static Request.Builder buildRequestBuilder(final String url, final Map<String, ?> form,
        final HTTPMethod method) {
        switch (method) {
            case GET:
                return new Request.Builder()
                    .url(buildHttpUrl(url, form))
                    .get();
            case HEAD:
                return new Request.Builder()
                    .url(buildHttpUrl(url, form))
                    .head();
            case OPTIONS:
                return new Request.Builder()
                    .url(buildHttpUrl(url, form))
                    .method(method.value(), null);
            case PUT:
                return new Request.Builder()
                    .url(buildHttpUrl(url))
                    .put(buildFormBody(form));
            case PATCH:
                return new Request.Builder()
                    .url(buildHttpUrl(url))
                    .patch(buildFormBody(form));
            case DELETE:
                return new Request.Builder()
                    .url(buildHttpUrl(url))
                    .delete(buildFormBody(form));
            default:
                return new Request.Builder()
                    .url(buildHttpUrl(url))
                    .post(buildFormBody(form));
        }
    }

    /**
     * buildHttpUrl.
     *
     * @param url url
     * @return HttpUrl
     */
    public static HttpUrl buildHttpUrl(final String url) {
        return buildHttpUrl(url, null);
    }

    /**
     * buildHttpUrl.
     *
     * @param url  url
     * @param form form
     * @return HttpUrl
     */
    public static HttpUrl buildHttpUrl(final String url, final Map<String, ?> form) {
        HttpUrl.Builder urlBuilder = HttpUrl.parse(url).newBuilder();
        if (Objects.nonNull(form) && !form.isEmpty()) {
            for (Map.Entry<String, ?> entry : form.entrySet()) {
                urlBuilder.addQueryParameter(entry.getKey(), String.valueOf(entry.getValue()));
            }
        }
        return urlBuilder.build();
    }

    /**
     * buildFormBody.
     *
     * @param form form
     * @return FormBody
     */
    public static FormBody buildFormBody(final Map<String, ?> form) {
        FormBody.Builder paramBuilder = new FormBody.Builder(StandardCharsets.UTF_8);
        for (Map.Entry<String, ?> entry : form.entrySet()) {
            paramBuilder.add(entry.getKey(), String.valueOf(entry.getValue()));
        }
        return paramBuilder.build();
    }

    protected void initHttpClient(final HttpToolConfig httpToolConfig) {
        HttpLoggingInterceptor httpLoggingInterceptor = new HttpLoggingInterceptor(s -> {
            if (LOG.isDebugEnabled()) {
                LOG.debug(s);
            }
        });
        httpLoggingInterceptor.setLevel(Level.BODY);
        httpClient = new OkHttpClient.Builder()
            .addInterceptor(httpLoggingInterceptor)
            .connectTimeout(httpToolConfig.connectTimeoutSeconds, TimeUnit.SECONDS)
            .readTimeout(httpToolConfig.readTimeoutSeconds, TimeUnit.SECONDS)
            .writeTimeout(httpToolConfig.writeTimeoutSeconds, TimeUnit.SECONDS)
            .cookieJar(new CookieJar() {
                @Override
                public void saveFromResponse(final HttpUrl httpUrl, final List<Cookie> list) {
                    if (Objects.isNull(httpUrl)) {
                        return;
                    }
                    if (Objects.isNull(list)) {
                        cookieStore.remove(httpUrl.host());
                        return;
                    }
                    cookieStore.put(httpUrl.host(), list);
                }

                @Override
                public List<Cookie> loadForRequest(final HttpUrl httpUrl) {
                    List<Cookie> cookies = cookieStore.get(httpUrl.host());
                    return Objects.nonNull(cookies) ? cookies : new ArrayList<>();
                }
            }).build();
    }

    /**
     * get request.
     *
     * @param url    url
     * @param header header
     * @return String
     * @throws IOException IOException
     */
    public String get(final String url, final Map<String, String> header) throws IOException {
        Request.Builder builder = new Request.Builder().url(url).get();
        addHeader(builder, header);
        return reqString(builder.build());
    }

    /**
     * Submit the form.
     *
     * @param url    url
     * @param form   param
     * @param header header
     * @param method http method
     * @return String
     * @throws IOException IOException
     */
    public String request(final String url, final Map<String, ?> form, final Map<String, String> header,
        final HTTPMethod method) throws IOException {
        Request.Builder requestBuilder = buildRequestBuilder(url, form, method);
        addHeader(requestBuilder, header);
        return reqString(requestBuilder.build());
    }

    /**
     * request json data，contentType=application/json.
     *
     * @param url    url
     * @param json   json
     * @param header header
     * @param method method
     * @return Response
     * @throws IOException IOException
     */
    public Response requestJson(final String url, final String json,
        final Map<String, String> header, final HTTPMethod method) throws IOException {
        RequestBody body = RequestBody.create(MEDIA_TYPE_JSON, json);
        Request.Builder requestBuilder = new Request.Builder()
            .url(url)
            .method(method.value(), HttpMethod.requiresRequestBody(method.value()) ? body : null);
        addHeader(requestBuilder, header);

        Request request = requestBuilder.build();
        return httpClient
            .newCall(request)
            .execute();
    }

    /**
     * requestFileString.
     *
     * @param url    url
     * @param form   form
     * @param header header
     * @param files  files
     * @return String
     * @throws IOException IOException
     */
    public String requestFileString(final String url, final Map<String, ?> form, final Map<String, String> header,
        final List<UploadFile> files) throws IOException {
        return requestFile(url, form, header, files).body().string();
    }

    /**
     * Submit the form and upload the file.
     *
     * @param url    url
     * @param form   form
     * @param header header
     * @param files  files
     * @return Response
     * @throws IOException IOException
     */
    public Response requestFile(final String url, final Map<String, ?> form, final Map<String, String> header,
        final List<UploadFile> files)
        throws IOException {
        MultipartBody.Builder bodyBuilder = new MultipartBody.Builder();
        bodyBuilder.setType(MultipartBody.FORM);

        for (UploadFile uploadFile : files) {
            bodyBuilder.addFormDataPart(uploadFile.getName(),
                // The name of the file, which is used by the server for parsing.
                uploadFile.getFileName(),
                // Create the requestbody and put the uploaded file into the.
                RequestBody.create(null, uploadFile.getFileData())
            );
        }

        for (Map.Entry<String, ?> entry : form.entrySet()) {
            bodyBuilder.addFormDataPart(entry.getKey(), String.valueOf(entry.getValue()));
        }

        RequestBody requestBody = bodyBuilder.build();
        Request.Builder builder = new Request.Builder().url(buildHttpUrl(url)).post(requestBody);
        addHeader(builder, header);

        Request request = builder.build();
        return httpClient.newCall(request).execute();
    }

    /**
     * request.
     *
     * @param url    url
     * @param form   form
     * @param header header
     * @param method method
     * @param files  files
     * @return Response
     * @throws IOException IOException
     */
    public Response requestCall(final String url, final Map<String, ?> form, final Map<String, String> header,
        final HTTPMethod method, final List<UploadFile> files) throws IOException {
        if (Objects.nonNull(files) && !files.isEmpty()) {
            return requestFile(url, form, header, files);
        } else if (isJsonRequest(header)) {
            return requestJson(url, JsonUtils.toJson(form), header, method);
        } else {
            return requestForResponse(url, form, header, method);
        }
    }

    /**
     * request data.
     *
     * @param url    request url
     * @param form   request data
     * @param header header
     * @param method method
     * @return Response Response
     * @throws IOException IOException
     */
    public Response requestForResponse(final String url, final Map<String, ?> form, final Map<String, String> header,
        final HTTPMethod method) throws IOException {
        return requestForResponse(url, form, header, method, true);
    }

    /**
     * request data with configurable redirect handling.
     *
     * @param url request url
     * @param form request data
     * @param header header
     * @param method method
     * @param followRedirects whether redirects should be followed
     * @return Response
     * @throws IOException IOException
     */
    public Response requestForResponse(final String url, final Map<String, ?> form, final Map<String, String> header,
        final HTTPMethod method, final boolean followRedirects) throws IOException {
        Request.Builder requestBuilder = buildRequestBuilder(url, form, method);
        addHeader(requestBuilder, header);
        Request request = requestBuilder.build();
        OkHttpClient client = followRedirects ? httpClient : httpClient.newBuilder()
            .followRedirects(false)
            .followSslRedirects(false)
            .build();
        return client
            .newCall(request)
            .execute();
    }

    /**
     * Fetch an external document using DNS returned by {@link UrlSecurityUtils#validatedDns}.
     * The URL must be the same URL that was validated. Isolate connections from the ordinary
     * client, bypass proxies and reject redirects so only validated destinations are used.
     * @param url validated URL
     * @param validatedDns pinned DNS for the validated URL
     * @return response which the caller must close
     * @throws IOException if the request fails
     */
    public Response requestForValidatedResponse(final String url, final Dns validatedDns) throws IOException {
        OkHttpClient client = httpClient.newBuilder()
                .dns(validatedDns)
                .proxy(Proxy.NO_PROXY)
                .connectionPool(new ConnectionPool(0, 1, TimeUnit.SECONDS))
                .followRedirects(false)
                .followSslRedirects(false)
                .build();
        return client.newCall(new Request.Builder().url(url).get().build()).execute();
    }

    /**
     * download file.
     *
     * @param url    request url
     * @param form   request data
     * @param header header
     * @return InputStream backed by the response, or null when the response is not successful or has no body
     * @throws IOException IOException
     */
    public InputStream downloadFile(final String url, final Map<String, ?> form,
        final Map<String, String> header) throws IOException {
        Request.Builder requestBuilder = buildRequestBuilder(url, form, HTTPMethod.GET);
        addHeader(requestBuilder, header);

        Request request = requestBuilder.build();
        Response response = httpClient
                .newCall(request)
                .execute();
        if (!response.isSuccessful()) {
            response.close();
            return null;
        }
        ResponseBody body = response.body();
        if (Objects.isNull(body)) {
            response.close();
            return null;
        }
        InputStream bodyStream;
        try {
            bodyStream = body.byteStream();
        } catch (RuntimeException ex) {
            response.close();
            throw ex;
        }
        return new FilterInputStream(bodyStream) {
            @Override
            public void close() throws IOException {
                try {
                    super.close();
                } finally {
                    response.close();
                }
            }
        };
    }

    /**
     * Replace the cookie store with a defensive copy backed by a {@link ConcurrentHashMap}.
     * Subsequent mutations to the caller's map are not reflected, {@code null} maps reset the store
     * to empty, and entries with {@code null} keys or values are ignored.
     *
     * @param cookieStore cookieStore
     */
    public void setCookieStore(final Map<String, List<Cookie>> cookieStore) {
        Map<String, List<Cookie>> concurrentStore = new ConcurrentHashMap<>();
        if (Objects.nonNull(cookieStore)) {
            for (Map.Entry<String, List<Cookie>> entry : cookieStore.entrySet()) {
                if (Objects.nonNull(entry.getKey()) && Objects.nonNull(entry.getValue())) {
                    concurrentStore.put(entry.getKey(), entry.getValue());
                }
            }
        }
        this.cookieStore = concurrentStore;
    }

    /**
     * setHttpClient.
     *
     * @param httpClient httpClient
     */
    public void setHttpClient(final OkHttpClient httpClient) {
        this.httpClient = httpClient;
    }

    private void addHeader(final Request.Builder builder, final Map<String, String> header) {
        if (Objects.nonNull(header)) {
            Set<Map.Entry<String, String>> entrySet = header.entrySet();
            for (Map.Entry<String, String> entry : entrySet) {
                builder.addHeader(entry.getKey(), String.valueOf(entry.getValue()));
            }
        }
    }

    /**
     * Whether the headers select the JSON branch of {@link #requestCall}: okhttp then sends
     * the url as-is with the form serialized as the JSON body, so the form map never reaches
     * the query string. Static and public so callers that must mirror the dispatch (the
     * sandbox sign target) share this single source of truth.
     *
     * @param headers request headers
     * @return true when Content-Type is application/json
     */
    public static boolean isJsonRequest(final Map<String, String> headers) {
        try {
            return Objects.compare(
                MEDIA_TYPE_JSON,
                MediaType.parse(headers.get("Content-Type")),
                Comparator.comparing(o -> String.format("%s/%s", o.type(), o.subtype()))
            ) == 0;
        } catch (Exception e) {
            LOG.error("parse http client json request error: ", e);
            return false;
        }
    }

    private String reqString(final Request request) throws IOException {
        try (Response response = httpClient
            .newCall(request)
            .execute()) {
            if (response.code() != HttpStatus.SC_OK) {
                throw new IOException(response.toString());
            }
            return response.body().string();
        }
    }

    public enum HTTPMethod {
        GET,
        POST,
        PUT,
        HEAD,
        DELETE,
        PATCH,
        OPTIONS;

        HTTPMethod() {
        }

        /**
         * fromValue.
         *
         * @param v v
         * @return HTTPMethod
         */
        public static HTTPMethod fromValue(final String v) {
            return valueOf(v.toUpperCase());
        }

        /**
         * value().
         *
         * @return String
         */
        public String value() {
            return this.name();
        }
    }

    /**
     * Read response body with a size limit to prevent excessive memory usage.
     *
     * @param responseBody the response body to read
     * @param maxBodySize  maximum allowed body size in bytes
     * @return the response body as a string
     * @throws IOException              if an I/O error occurs
     * @throws IllegalArgumentException if the body exceeds maxBodySize
     */
    public static String readLimitedResponseBody(final ResponseBody responseBody, final long maxBodySize) throws IOException {
        if (Objects.isNull(responseBody)) {
            throw new IllegalArgumentException("Response body is empty");
        }
        if (maxBodySize < 0) {
            throw new IllegalArgumentException("Max response body size must not be negative");
        }

        long contentLength = responseBody.contentLength();
        if (contentLength > maxBodySize) {
            throw new IllegalArgumentException(String.format(
                    "Response body exceeds maximum size of %d bytes", maxBodySize));
        }

        ByteArrayOutputStream outputStream = contentLength > 0
                ? new ByteArrayOutputStream((int) Math.min(contentLength, Integer.MAX_VALUE))
                : new ByteArrayOutputStream();
        byte[] buffer = new byte[READ_BUFFER_SIZE];
        long totalBytes = 0;
        try (InputStream inputStream = responseBody.byteStream()) {
            int bytesRead;
            while ((bytesRead = inputStream.read(buffer)) != -1) {
                totalBytes += bytesRead;
                if (totalBytes > maxBodySize) {
                    throw new IllegalArgumentException(String.format(
                            "Response body exceeds maximum size of %d bytes", maxBodySize));
                }
                outputStream.write(buffer, 0, bytesRead);
            }
        }

        Charset charset = Objects.isNull(responseBody.contentType())
                ? StandardCharsets.UTF_8
                : responseBody.contentType().charset(StandardCharsets.UTF_8);
        return outputStream.toString(charset.name());
    }

    public static class HttpToolConfig {

        private int connectTimeoutSeconds = 10;

        private int readTimeoutSeconds = 10;

        private int writeTimeoutSeconds = 10;

        /**
         * Request timeout.
         *
         * @return int
         */
        public int getConnectTimeoutSeconds() {
            return connectTimeoutSeconds;
        }

        /**
         * setConnectTimeoutSeconds.
         *
         * @param connectTimeoutSeconds connectTimeoutSeconds
         */
        public void setConnectTimeoutSeconds(final int connectTimeoutSeconds) {
            this.connectTimeoutSeconds = connectTimeoutSeconds;
        }

        /**
         * HTTP read timeout.
         *
         * @return int
         */
        public int getReadTimeoutSeconds() {
            return readTimeoutSeconds;
        }

        /**
         * setReadTimeoutSeconds.
         *
         * @param readTimeoutSeconds readTimeoutSeconds
         */
        public void setReadTimeoutSeconds(final int readTimeoutSeconds) {
            this.readTimeoutSeconds = readTimeoutSeconds;
        }

        /**
         * HTTP write timeout.
         *
         * @return int
         */
        public int getWriteTimeoutSeconds() {
            return writeTimeoutSeconds;
        }

        /**
         * setWriteTimeoutSeconds.
         *
         * @param writeTimeoutSeconds writeTimeoutSeconds
         */
        public void setWriteTimeoutSeconds(final int writeTimeoutSeconds) {
            this.writeTimeoutSeconds = writeTimeoutSeconds;
        }
    }

    /**
     * Upload File bean.
     */
    public static class UploadFile implements Serializable {

        private static final long serialVersionUID = -1100614660944996398L;

        private String name;

        private String fileName;

        private byte[] fileData;

        private String md5;

        /**
         * Upload File.
         *
         * @param name The form name cannot be duplicate.
         * @param file file
         * @throws IOException IOException
         */
        public UploadFile(final String name, final File file) throws IOException {
            this(name, file.getName(), FileUtils.toBytes(file));
        }

        /**
         * UploadFile.
         *
         * @param name     The form name cannot be duplicate.
         * @param fileName fileName
         * @param input    inputStream
         * @throws IOException IOException
         */
        public UploadFile(final String name, final String fileName, final InputStream input) throws IOException {
            this(name, fileName, FileUtils.toBytes(input));
        }

        /**
         * The form name cannot be duplicate.
         *
         * @param name     The form name cannot be duplicate.
         * @param fileName fileName
         * @param fileData fileData
         */
        public UploadFile(final String name, final String fileName, final byte[] fileData) {
            super();
            this.name = name;
            this.fileName = fileName;
            this.fileData = fileData;
            this.md5 = DigestUtils.md5Hex(fileData);
        }

        /**
         * getName.
         *
         * @return String
         */
        public String getName() {
            return name;
        }

        /**
         * setName.
         *
         * @param name name
         */
        public void setName(final String name) {
            this.name = name;
        }

        /**
         * getFileName.
         *
         * @return String
         */
        public String getFileName() {
            return fileName;
        }

        /**
         * setFileName.
         *
         * @param fileName fileName
         */
        public void setFileName(final String fileName) {
            this.fileName = fileName;
        }

        /**
         * getFileData.
         *
         * @return byte[]
         */
        public byte[] getFileData() {
            return fileData;
        }

        /**
         * setFileData.
         *
         * @param fileData fileData
         */
        public void setFileData(final byte[] fileData) {
            this.fileData = fileData;
        }

        /**
         * getMd5.
         *
         * @return String
         */
        public String getMd5() {
            return md5;
        }

        /**
         * setMd5.
         *
         * @param md5 md5
         */
        public void setMd5(final String md5) {
            this.md5 = md5;
        }
    }

    public static class FileUtils {

        /**
         * The default buffer size to use.
         */
        private static final int DEFAULT_BUFFER_SIZE = 1024 * 4;

        private static final int EOF = -1;

        /**
         * InputStream to byte[].
         *
         * @param input input
         * @return byte
         * @throws IOException IOException
         */
        public static byte[] toBytes(final InputStream input) throws IOException {
            ByteArrayOutputStream output = new ByteArrayOutputStream();
            int n = 0;
            byte[] buffer = new byte[DEFAULT_BUFFER_SIZE];

            while (EOF != (n = input.read(buffer))) {
                output.write(buffer, 0, n);
            }
            return output.toByteArray();
        }

        /**
         * file to bytes.
         *
         * @param file file
         * @return byte
         * @throws IOException IOException
         */
        public static byte[] toBytes(final File file) throws IOException {
            if (file.exists()) {
                if (file.isDirectory()) {
                    throw new IOException("File '" + file + "' exists but is a directory");
                }
                if (!file.canRead()) {
                    throw new IOException("File '" + file + "' cannot be read");
                }
            } else {
                throw new FileNotFoundException("File '" + file + "' does not exist");
            }
            InputStream input = null;
            try {
                input = Files.newInputStream(file.toPath());
                return toBytes(input);
            } finally {
                try {
                    if (Objects.nonNull(input)) {
                        input.close();
                    }
                } catch (IOException ioe) {
                    LOG.error("toBytes error", ioe);
                }
            }
        }
    }
}
