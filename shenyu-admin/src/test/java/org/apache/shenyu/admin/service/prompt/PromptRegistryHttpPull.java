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

package org.apache.shenyu.admin.service.prompt;

import jakarta.servlet.ServletRegistration;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import okhttp3.OkHttpClient;
import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.controller.ConfigController;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.model.vo.NamespaceVO;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.admin.service.NamespaceService;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.http.AccessTokenManager;
import org.apache.shenyu.sync.data.http.HttpSyncDataService;
import org.apache.shenyu.sync.data.http.config.HttpConfig;
import org.springframework.boot.web.embedded.tomcat.TomcatServletWebServerFactory;
import org.springframework.boot.web.server.WebServer;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.net.InetAddress;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Supplier;

import static org.awaitility.Awaitility.await;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/** Runs the real Admin fetch and async listener endpoints and gateway polling loop on loopback. */
final class PromptRegistryHttpPull extends HttpLongPollingDataChangedListener implements AutoCloseable {

    private final String namespace;

    private final WebServer server;

    private final Set<String> acknowledgements = ConcurrentHashMap.newKeySet();

    private final AtomicBoolean offline = new AtomicBoolean();

    private final AtomicBoolean fetchFailed = new AtomicBoolean();

    private HttpSyncDataService client;

    PromptRegistryHttpPull(final String namespace, final Path temp, final Supplier<List<PluginData>> rows) {
        super(properties());
        this.namespace = namespace;
        NamespacePluginService plugins = mock(NamespacePluginService.class);
        when(plugins.listAll(namespace)).thenAnswer(call -> rows.get());
        ReflectionTestUtils.setField(this, "namespacePluginService", plugins);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            updateCache(group, List::of, namespace);
        }
        NamespaceService namespaces = mock(NamespaceService.class);
        when(namespaces.findByNamespaceId(namespace)).thenReturn(new NamespaceVO());
        ConfigController endpoints = new ConfigController(this, namespaces, mock(MachineAccessPolicy.class));
        TomcatServletWebServerFactory factory = new TomcatServletWebServerFactory(0);
        factory.setAddress(InetAddress.getLoopbackAddress());
        factory.setBaseDirectory(temp.toFile());
        server = factory.getWebServer(context -> {
            ServletRegistration.Dynamic servlet = context.addServlet("configs", new HttpServlet() {
                @Override
                protected void doGet(final HttpServletRequest req, final HttpServletResponse res) throws IOException {
                    if (offline.get()) {
                        fetchFailed.set(true);
                        res.sendError(HttpServletResponse.SC_SERVICE_UNAVAILABLE);
                        return;
                    }
                    res.setContentType("application/json");
                    res.getWriter().write(GsonUtils.getGson().toJson(endpoints.fetchConfigs(req.getParameterValues("groupKeys"),
                            req.getParameter("namespaceId"), req.getHeader(Constants.X_SHENYU_DISCOVERY_PAYLOAD), res)));
                }

                @Override
                protected void doPost(final HttpServletRequest req, final HttpServletResponse res) {
                    acknowledgements.add(req.getParameter(ConfigGroupEnum.PLUGIN.name()));
                    endpoints.listener(req, res);
                }
            });
            servlet.setAsyncSupported(true);
            servlet.addMapping(Constants.SHENYU_ADMIN_PATH_CONFIGS_FETCH, Constants.SHENYU_ADMIN_PATH_CONFIGS_LISTENER);
        });
        server.start();
    }

    private static HttpSyncProperties properties() {
        HttpSyncProperties properties = new HttpSyncProperties();
        properties.setCacheRebuildWindow(Duration.ZERO);
        return properties;
    }

    void connect(final PluginDataSubscriber receiver) {
        HttpConfig http = new HttpConfig();
        http.setUrl("http://localhost:" + server.getPort());
        ShenyuConfig gateway = new ShenyuConfig();
        gateway.setNamespace(namespace);
        AccessTokenManager token = mock(AccessTokenManager.class);
        when(token.getAccessToken()).thenReturn("test");
        client = new HttpSyncDataService(http, receiver, new OkHttpClient(), List.of(), List.of(), List.of(), List.of(), List.of(), token, gateway);
    }

    void changePlugin(final PluginData row) {
        onPluginChanged(List.of(row), DataEventTypeEnum.UPDATE);
    }

    void awaitCurrentBatch() {
        ConfigData<?> current = fetchConfig(ConfigGroupEnum.PLUGIN, namespace);
        String expected = current.getMd5() + "," + current.getLastModifyTime();
        await().atMost(Duration.ofSeconds(20)).until(() -> acknowledgements.contains(expected));
    }

    void disconnectFetches() {
        offline.set(true);
    }

    void awaitFailedFetch() {
        await().atMost(Duration.ofSeconds(10)).untilTrue(fetchFailed);
    }

    void restoreFetches() {
        offline.set(false);
    }

    @Override
    public void close() {
        if (Objects.nonNull(client)) {
            client.close();
        }
        afterPluginChanged(List.of(), DataEventTypeEnum.UPDATE, namespace);
        server.stop();
        destroy();
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            CACHE.remove(buildCacheKey(namespace, group.name()));
        }
    }
}
