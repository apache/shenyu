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

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import jakarta.websocket.Session;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.listener.AiProxySelectorResolverInvalidator;
import org.apache.shenyu.admin.listener.DataChangedEventDispatcher;
import org.apache.shenyu.admin.listener.RecordLogDataChangedAdapterListener;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.listener.websocket.WebsocketCollector;
import org.apache.shenyu.admin.listener.websocket.WebsocketDataChangedListener;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.impl.NamespacePluginServiceImpl;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.prompt.AiPromptPlugin;
import org.apache.shenyu.plugin.ai.prompt.PromptGatewayRegistry;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.utils.AiPassthroughPolicy;
import org.apache.shenyu.plugin.sync.data.websocket.handler.PluginDataHandler;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.MockedStatic;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.support.TransactionTemplate;
import org.springframework.web.reactive.function.server.ServerRequest;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.nio.file.Path;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.Signature;
import java.time.Clock;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

class PromptRegistryLifecycleTest {

    private static final String NS = "registry-test";

    private static final String CONFIG = "c".repeat(64);

    private static final PromptRegistryService.Scope A = new PromptRegistryService.Scope(NS, "a", "support");

    private static final PromptRegistryService.Scope B = new PromptRegistryService.Scope(NS, "b", "support");

    private static final Map<String, String> DEPS = Map.of("tool_schema_version", "unused", "retriever_version", "unused", "index_version", "unused",
            "safety_policy_version", "safety-1", "eval_set_version", "eval-1");

    private static final String CHAT = "{\"shenyu_prompt_variables\":{\"name\":\"Alice\"},\"messages\":[{\"role\":\"tool\",\"content\":\"{\\\"id\\\":1}\"}]}";

    private final List<String> frames = new CopyOnWriteArrayList<>();

    private final AtomicLong now = new AtomicLong(1800000000000L);

    private final AtomicReference<String> actor = new AtomicReference<>("editor");

    private final PromptRegistryPolicy policies = new PromptRegistryPolicy();

    private final NamespacePluginRelMapper relations = mock(NamespacePluginRelMapper.class);

    private final NamespacePluginVO link = new NamespacePluginVO();

    private PromptRegistryService registry;

    private PromptRegistrySync sync;

    private MockedStatic<SessionUtil> session;

    private KeyPair signer;

    private TransactionTemplate tx;

    private StaticApplicationContext app;

    private Session peer;

    private DataChangedEventDispatcher dispatcher;

    @BeforeEach
    void prepare() throws Exception {
        DriverManagerDataSource db = new DriverManagerDataSource("jdbc:h2:mem:" + UUID.randomUUID() + ";DB_CLOSE_DELAY=-1", "sa", "");
        JdbcTemplate jdbc = new JdbcTemplate(db);
        jdbc.execute("CREATE TABLE ai_prompt_registry(record_key VARCHAR(64) PRIMARY KEY, record_kind VARCHAR(16), generation BIGINT, content CLOB)");
        tx = new TransactionTemplate(new DataSourceTransactionManager(db));
        signer = KeyPairGenerator.getInstance("Ed25519").generateKeyPair();
        configure(true);
        PluginMapper plugins = mock(PluginMapper.class);
        PluginDO plugin = new PluginDO();
        plugin.setId("52");
        when(plugins.selectByName("aiPrompt")).thenReturn(plugin);
        link.setName("aiPrompt");
        link.setPluginId("52");
        link.setEnabled(true);
        link.setSort(170);
        link.setNamespaceId(NS);
        when(relations.selectByPluginIdAndNamespaceId("52", NS)).thenReturn(link);
        app = new StaticApplicationContext();
        WebsocketDataChangedListener transport = mock(WebsocketDataChangedListener.class);
        org.mockito.Mockito.doAnswer(call -> {
            frames.add(GsonUtils.getGson().toJson(call.getArgument(0, List.class)));
            return null;
        }).when(transport).onPluginChanged(org.mockito.ArgumentMatchers.anyList(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.anyString());
        app.getBeanFactory().registerSingleton("transport", transport);
        app.getBeanFactory().registerSingleton("audit", mock(RecordLogDataChangedAdapterListener.class));
        app.getBeanFactory().registerSingleton("invalidator", mock(AiProxySelectorResolverInvalidator.class));
        app.refresh();
        peer = peer(true);
        new WebsocketCollector().onOpen(peer);
        dispatcher = new DataChangedEventDispatcher(app);
        ReflectionTestUtils.setField(dispatcher, "clusterProperties", new ClusterProperties());
        dispatcher.afterPropertiesSet();
        PromptRegistryStore store = new PromptRegistryStore(jdbc);
        app.addApplicationListener(dispatcher);
        sync = new PromptRegistrySync(store, plugins, relations, app, policies);
        dispatcher.setPromptRegistrySync(sync);
        NamespaceUserService memberships = mock(NamespaceUserService.class);
        when(memberships.listNamespaceIdByUserId("editor")).thenReturn(List.of(NS));
        when(memberships.listNamespaceIdByUserId("publisher")).thenReturn(List.of(NS));
        when(memberships.listNamespaceIdByUserId("evaluator")).thenReturn(List.of(NS));
        Clock clock = mock(Clock.class);
        when(clock.millis()).thenAnswer(call -> now.getAndIncrement());
        registry = new PromptRegistryService(store, policies, memberships, sync, clock);
        session = mockStatic(SessionUtil.class);
        session.when(SessionUtil::visitorId).thenAnswer(call -> actor.get());
    }

    private Session peer(final boolean capable) {
        Session gateway = mock(Session.class);
        when(gateway.isOpen()).thenReturn(true);
        when(gateway.getUserProperties()).thenReturn(Map.of(org.apache.shenyu.common.constant.Constants.SHENYU_NAMESPACE_ID, NS,
                org.apache.shenyu.common.constant.Constants.X_SHENYU_PROMPT_REGISTRY, capable));
        return gateway;
    }

    private void configure(final boolean allowSafetyPin) {
        PromptRegistryPolicy.Evaluation policy = new PromptRegistryPolicy.Evaluation("policy-1", Base64.getEncoder().encodeToString(signer.getPublic().getEncoded()),
                new PromptRegistryPolicy.Thresholds(9000, 9900, 200, 100), new PromptRegistryPolicy.Window(50, 10, 1, 60000), 1000);
        PromptRegistryPolicy.Inventory inventory = new PromptRegistryPolicy.Inventory(Set.of("model-1"), Map.of("safety_policy_version",
                allowSafetyPin ? Set.of("safety-1") : Set.of(), "eval_set_version", Set.of("eval-1")), CONFIG);
        PromptRegistryPolicy.Tenant tenant = new PromptRegistryPolicy.Tenant(Set.of("editor"), Set.of("publisher"), Set.of("evaluator"), policy, inventory);
        policies.setNamespaces(Map.of(NS, Map.of("a", tenant, "b", tenant)));
    }

    @AfterEach
    void closeSession() {
        session.close();
        new WebsocketCollector().onClose(peer);
        app.close();
    }

    @Test
    void holdsAnAdmittedStreamAcrossCanaryPromotionReconnectAndRollback() throws Exception {
        PromptManifest a1 = freeze(A, "v1", 0);
        PromptManifest a2 = freeze(A, "v2", 1);
        String first = offline(A, a1);
        String second = offline(A, a2);
        Gateway live = new Gateway();
        Gateway disconnected = new Gateway();
        PromptRegistryService.History h1 = action(A, "PUBLISH", "v1", 0, first, null, 0);
        live.refresh(frames.get(0));
        disconnected.refresh(frames.get(0));
        Sinks.One<Void> stream = Sinks.one();
        AtomicReference<String> body = new AtomicReference<>();
        ServerWebExchange exchange = live.exchange("ann", CHAT);
        StepVerifier.create(live.run(exchange, upstream -> ServerRequest.create(upstream, ServerCodecConfigurer.create().getReaders()).bodyToMono(String.class)
                .doOnNext(body::set).then(stream.asMono())))
                .then(() -> {
                    assertEquals("a-v1 Alice", text(body.get()));
                    assertEquals("v1", exchange.<AiPromptRequestFacts>getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE).revision().promptVersion());
                    final PromptRegistryService.History canary = action(A, "CANARY", "v2", h1.generation(), second, null, 1000);
                    live.apply(frames.get(frames.size() - 1));
                    PromptReleaseSnapshot.Release released = sync.snapshot(NS).find("a", "support");
                    assertEquals(released.select("ann").identity().promptVersion(), live.version("ann"));
                    assertEquals("v1", disconnected.version("ann"));
                    long start = released.startedAt();
                    PromptEvaluation online = receipt(a2, new PromptEvaluation.Window("online", canary.generation(), start, start + 1), 80);
                    actor.set("evaluator");
                    String onlineId = registry.submitEvidence(A, online);
                    action(A, "PROMOTE", "v2", canary.generation(), second, onlineId, 0);
                    live.apply(frames.get(frames.size() - 1));
                    assertEquals("v2", live.version("ann"));
                    assertEquals("v1", exchange.<AiPromptRequestFacts>getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE).revision().promptVersion());
                    assertEquals("a-v1 Alice", text(body.get()));
                    stream.tryEmitEmpty();
                }).verifyComplete();
        PluginData reconnect = PluginData.builder().id("52").name("aiPrompt").namespaceId(NS).enabled(true).sort(170).build();
        sync.project(reconnect);
        disconnected.refresh(GsonUtils.getGson().toJson(List.of(reconnect)));
        assertEquals("v2", disconnected.version("ann"));
        disconnected.apply(frames.get(0));
        assertEquals("v2", disconnected.version("ann"));
        long stable = sync.snapshot(NS).find("a", "support").generation();
        action(A, "ROLLBACK", "v1", stable, first, null, 0);
        live.apply(frames.get(frames.size() - 1));
        assertEquals("v1", live.version("ann"));
        assertEquals(a2, stored(A, "v2"));
    }

    @Test
    void publishedPromptAndFullRefreshUseTheSameResolvedOrder() {
        NamespacePluginVO anchor = new NamespacePluginVO();
        anchor.setName("sign");
        anchor.setNamespaceId(NS);
        anchor.setSort(20);
        link.setSort(0);
        link.setSortAfter(Set.of("sign"));
        when(relations.selectAllByNamespaceId(NS)).thenReturn(List.of(link, anchor));
        PromptManifest first = freeze(A, "v1", 0);
        action(A, "PUBLISH", "v1", 0, offline(A, first), null, 0);

        PluginData published = GsonUtils.getGson().fromJson(frames.get(0), PluginData[].class)[0];
        assertTrue(published.getSort() > anchor.getSort());
        assertEquals(link.getSortAfter(), published.getSortAfter());
        assertNotNull(published.getPromptRegistry());
        NamespacePluginServiceImpl service = new NamespacePluginServiceImpl(relations, null, null, null, null, null);
        service.setPromptRegistrySync(sync);
        assertEquals(published, service.listAll(NS).get(0));
    }

    @Test
    void boundResponsesCannotBeForwardedThroughAChatDecoder() {
        PromptManifest first = freeze(A, "v1", 0);
        action(A, "PUBLISH", "v1", 0, offline(A, first), null, 0);
        Gateway gateway = new Gateway();
        gateway.refresh(frames.get(frames.size() - 1));
        String body = "{\"shenyu_prompt_variables\":{\"name\":\"Alice\"},\"input\":\"hello\"}";
        ServerWebExchange exchange = gateway.exchange("ann", body).mutate().request(request -> request.path("/v1/responses")).build();
        try (PromptRegistryUpstream upstream = new PromptRegistryUpstream()) {
            gateway.run(exchange, upstream::forward).block();
            assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
            assertTrue(AiPassthroughPolicy.isIncompatible(exchange));
            assertTrue(upstream.received().isEmpty());
        }
    }

    @Test
    void tracesRealProviderCacheAndAuditAcrossAnEquivalentlyRenderedNewVersion() {
        final String body = CHAT.replace("\"tool\"", "\"user\"").replace("{\\\"id\\\":1}", "hello");
        PromptManifest first = freeze(A, "r7", 0, "unchanged ${name}");
        PromptManifest second = freeze(A, "r8", 1, "unchanged ${name}");
        String firstReceipt = offline(A, first);
        String secondReceipt = offline(A, second);
        Gateway gateway = new Gateway();
        PromptRegistryService.History initial = action(A, "PUBLISH", "r7", 0, firstReceipt, null, 0);
        gateway.refresh(frames.get(frames.size() - 1));
        try (PromptRegistryUpstream upstream = new PromptRegistryUpstream()) {
            gateway.run(gateway.exchange("ann", body), upstream::forward).block();
            upstream.awaitLogicalVersions("r7");
            gateway.run(gateway.exchange("ann", body), upstream::forward).block();
            upstream.awaitLogicalVersions("r7", "r7");
            assertEquals(1, upstream.received().size());
            assertEquals("unchanged Alice", text(upstream.received().get(0)));
            final PromptRegistryService.History canary = action(A, "CANARY", "r8", initial.generation(), secondReceipt, null, 1000);
            long start = sync.snapshot(NS).find("a", "support").startedAt();
            actor.set("evaluator");
            String online = registry.submitEvidence(A, receipt(second, new PromptEvaluation.Window("online", canary.generation(), start, now.get()), 80));
            action(A, "PROMOTE", "r8", canary.generation(), secondReceipt, online, 0);
            gateway.apply(frames.get(frames.size() - 1));
            gateway.run(gateway.exchange("ann", body), upstream::forward).block();
            upstream.awaitLogicalVersions("r7", "r7", "r8");
            assertEquals(2, upstream.received().size());
            assertEquals(text(upstream.received().get(0)), text(upstream.received().get(1)));
        }
    }

    @Test
    void rejectsForgedStaleEarlyWrongScopeAndRevokedEvidence() throws Exception {
        PromptManifest a = freeze(A, "v1", 0);
        final PromptManifest b = freeze(B, "v1", 0);
        actor.set("evaluator");
        PromptEvaluation valid = receipt(a, offlineWindow(), 80);
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(B, valid));
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(A, new PromptEvaluation(valid.binding(), valid.window(), valid.measures(), "AA==")));
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(A, receipt(a, offlineWindow(), 1)));
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(A, receipt(a, new PromptEvaluation.Window("offline", 0, 1, 100), 80)));
        assertThrows(UnauthorizedException.class, () -> registry.release(A, command("PUBLISH", "v1", 0, "missing", null, 0)));
        String first = offline(A, a);
        String other = offline(B, b);
        assertThrows(ResponseStatusException.class, () -> action(A, "PUBLISH", "v1", 0, other, null, 0));
        PromptRegistryService.Command publish = command("PUBLISH", "v1", 0, first, null, 0);
        actor.set("publisher");
        PromptRegistryService.History published = tx.execute(status -> registry.release(A, publish));
        assertEquals(published, tx.execute(status -> registry.release(A, publish)));
        assertEquals(1, frames.size());
        assertThrows(ResponseStatusException.class, () -> action(A, "WITHDRAW", null, 0, null, null, 0));
        configure(false);
        assertThrows(IllegalArgumentException.class, () -> action(A, "ROLLBACK", "v1", published.generation(), first, null, 0));
        assertEquals(1, frames.size());
        actor.set("foreign");
        assertThrows(UnauthorizedException.class, () -> registry.read(A, "version", "v1"));
    }

    @Test
    void tenantSpecificAliasesAndNativeFieldsSurviveUpdatesAndWithdrawal() throws Exception {
        PromptManifest a = freeze(A, "same", 0);
        final PromptManifest b = freeze(B, "same", 0);
        assertNotEquals(a.digest(), b.digest());
        final PromptRegistryService.History first = action(A, "PUBLISH", "same", 0, offline(A, a), null, 0);
        action(B, "PUBLISH", "same", 0, offline(B, b), null, 0);
        Gateway gateway = new Gateway();
        gateway.refresh(frames.get(frames.size() - 1));
        assertEquals("a-same Alice", text(gateway.body("ann", CHAT)));
        assertEquals("b-same Alice", text(gateway.body("bob", CHAT)));
        JsonObject forwarded = JsonParser.parseString(gateway.body("bob", CHAT)).getAsJsonObject();
        assertEquals("{\"id\":1}", forwarded.getAsJsonArray("messages").get(1).getAsJsonObject().get("content").getAsString());
        assertFalse(forwarded.has("shenyu_prompt_variables"));
        assertEquals(HttpStatus.FORBIDDEN, gateway.status("intruder", CHAT));
        assertEquals(HttpStatus.BAD_REQUEST, gateway.status("ann", CHAT.replace("Alice", "A".repeat(80))));
        action(A, "WITHDRAW", null, first.generation(), null, null, 0);
        gateway.refresh(frames.get(frames.size() - 1));
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
        assertEquals("same", gateway.version("bob"));
    }

    @Test
    void publishingRequiresAConnectedCompatibleFleetAndNoUnnegotiatedTransport() {
        PromptManifest first = freeze(A, "v1", 0);
        String receipt = offline(A, first);
        WebsocketCollector collector = new WebsocketCollector();
        collector.onClose(peer);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE,
                assertThrows(ResponseStatusException.class, () -> action(A, "PUBLISH", "v1", 0, receipt, null, 0)).getStatusCode());
        collector.onOpen(peer);
        Session legacy = peer(false);
        collector.onOpen(legacy);
        try {
            assertThrows(ResponseStatusException.class, () -> action(A, "PUBLISH", "v1", 0, receipt, null, 0));
        } finally {
            collector.onClose(legacy);
        }
        app.getBeanFactory().registerSingleton("anotherTransport", mock(HttpLongPollingDataChangedListener.class));
        assertThrows(ResponseStatusException.class, () -> action(A, "PUBLISH", "v1", 0, receipt, null, 0));
        assertEquals(0, frames.size());
    }

    @Test
    void ordinarySyncKeepsTheCommittedReleaseWhileAnOlderWebsocketPeerIsConnected() {
        PromptManifest first = freeze(A, "v1", 0);
        action(A, "PUBLISH", "v1", 0, offline(A, first), null, 0);
        Gateway gateway = new Gateway();
        gateway.refresh(frames.get(0));
        Session legacy = peer(false);
        WebsocketCollector collector = new WebsocketCollector();
        collector.onOpen(legacy);
        try {
            String projected = GsonUtils.getGson().toJson(List.of(projectedPrompt()));
            gateway.apply(projected);
            assertEquals("v1", gateway.version("ann"));
            gateway.refresh(projected);
            assertEquals("v1", gateway.version("ann"));
            assertThrows(ResponseStatusException.class, () -> sync.requireTransport(NS, false));
        } finally {
            collector.onClose(legacy);
        }
        assertEquals("v1", gateway.version("ann"));
    }

    @Test
    void removingFleetConfirmationRedactsManifestsUntilAConfirmedReconciliation() {
        PromptManifest first = freeze(A, "v1", 0);
        final PromptRegistryService.History firstRelease = action(A, "PUBLISH", "v1", 0, offline(A, first), null, 0);
        PromptManifest other = freeze(B, "v2", 0);
        action(B, "PUBLISH", "v2", 0, offline(B, other), null, 0);
        String previous = frames.get(frames.size() - 1);
        Gateway gateway = new Gateway();
        gateway.refresh(previous);
        assertEquals("v1", gateway.version("ann"));
        app.getBeanFactory().registerSingleton("newBroker", mock(HttpLongPollingDataChangedListener.class));
        PluginData projection = PluginData.builder().name("aiPrompt").namespaceId(NS).enabled(true).build();
        sync.project(projection);
        PromptReleaseSnapshot unavailable = GsonUtils.getGson().fromJson(projection.getPromptRegistry(), PromptReleaseSnapshot.class);
        assertTrue(unavailable.releases().isEmpty());
        gateway.apply(GsonUtils.getGson().toJson(List.of(projection)));
        gateway.apply(previous);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
        action(A, "WITHDRAW", null, firstRelease.generation(), null, null, 0);
        String withdrawal = frames.get(frames.size() - 1);
        PluginData withdrawn = GsonUtils.getGson().fromJson(withdrawal, PluginData[].class)[0];
        assertTrue(GsonUtils.getGson().fromJson(withdrawn.getPromptRegistry(), PromptReleaseSnapshot.class).releases().isEmpty());
        gateway.apply(withdrawal);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("bob", CHAT));
        policies.setConfirmedNonWebsocketNamespaces(Set.of(NS));
        gateway.refresh(GsonUtils.getGson().toJson(List.of(projectedPrompt())));
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
        assertEquals("v2", gateway.version("bob"));
    }

    @Test
    void pluginDisableAndEnableRestoreTheCommittedReleaseWithoutRepublishing() {
        PromptManifest first = freeze(A, "v1", 0);
        action(A, "PUBLISH", "v1", 0, offline(A, first), null, 0);
        Gateway gateway = new Gateway();
        PluginData plugin = projectedPrompt();
        SelectorData selector = SelectorData.builder().id("reactivation-selector").pluginName(plugin.getName()).namespaceId(NS)
                .type(SelectorTypeEnum.FULL_FLOW.getCode()).enabled(true).continued(true).logged(false).sort(0).build();
        final RuleData rule = RuleData.builder().id("reactivation-rule").selectorId(selector.getId()).pluginName(plugin.getName()).namespaceId(NS)
                .enabled(true).sort(0).handle("{\"registryAlias\":\"support\"}").build();
        final BaseDataCache cache = BaseDataCache.getInstance();
        final PluginData previous = cache.obtainPluginData(plugin.getName());
        try (MockedStatic<SpringBeanUtils> beans = mockStatic(SpringBeanUtils.class)) {
            SpringBeanUtils context = mock(SpringBeanUtils.class);
            beans.when(SpringBeanUtils::getInstance).thenReturn(context);
            when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
            gateway.refresh(frames.get(0));
            gateway.subscriber.onSelectorSubscribe(selector);
            gateway.subscriber.onRuleSubscribe(rule);
            final AiPromptRequestFacts published = gateway.routedFacts("ann");
            assertNotNull(published);
            assertEquals(first.digest(), published.revision().digest());
            plugin.setEnabled(false);
            gateway.apply(GsonUtils.getGson().toJson(List.of(plugin)));
            assertNull(gateway.routedFacts("ann"));
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
            plugin.setEnabled(true);
            gateway.apply(GsonUtils.getGson().toJson(List.of(plugin)));
            assertEquals(published, gateway.routedFacts("ann"));
        } finally {
            gateway.subscriber.unRuleSubscribe(rule);
            gateway.subscriber.unSelectorSubscribe(selector);
            cache.removePluginData(plugin);
            cache.cachePluginData(previous);
        }
    }

    @Test
    void requiresAnAuthoritativeColdStartAndNeverResurrectsDeletedReleases() {
        PromptManifest first = freeze(A, "v1", 0);
        String receipt = offline(A, first);
        final PromptRegistryService.History stable = action(A, "PUBLISH", "v1", 0, receipt, null, 0);
        String old = frames.get(frames.size() - 1);
        Gateway cold = new Gateway();
        cold.apply(old);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, cold.status("ann", CHAT));
        cold.refresh(old);
        assertEquals("v1", cold.version("ann"));
        action(A, "WITHDRAW", null, stable.generation(), null, null, 0);
        String withdrawn = frames.get(frames.size() - 1);
        cold.apply(withdrawn);
        cold.apply(old);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, cold.status("ann", CHAT));
        Gateway restart = new Gateway();
        restart.apply(old);
        restart.refresh(withdrawn);
        restart.apply(old);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, restart.status("ann", CHAT));
        final long tip = sync.snapshot(NS).generation();
        action(A, "ROLLBACK", "v1", tip, receipt, null, 0);
        String restored = frames.get(frames.size() - 1);
        cold.apply(restored);
        cold.delete(old);
        assertEquals("v1", cold.version("ann"));
        cold.delete(restored);
        cold.apply(restored);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, cold.status("ann", CHAT));
    }

    @Test
    void absentAuthoritativePluginRevokesAnAliasDespiteAnOlderOrUnversionedOrdinaryRow() {
        PromptManifest first = freeze(A, "v1", 0);
        final String receipt = offline(A, first);
        final PromptRegistryService.History issued = action(A, "PUBLISH", "v1", 0, receipt, null, 0);
        String old = frames.get(0);
        Gateway gateway = new Gateway();
        gateway.refresh(old);
        action(A, "ROLLBACK", "v1", issued.generation(), receipt, null, 0);
        final String newer = frames.get(frames.size() - 1);
        gateway.apply(newer);
        gateway.apply(old);
        assertEquals("v1", gateway.version("ann"));
        gateway.refresh("[]");
        gateway.apply(newer);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
        action(A, "ROLLBACK", "v1", sync.snapshot(NS).generation(), receipt, null, 0);
        final String latest = frames.get(frames.size() - 1);
        gateway.refresh(latest);
        PluginData plain = PluginData.builder().name("aiPrompt").namespaceId(NS).enabled(true).build();
        gateway.apply(GsonUtils.getGson().toJson(List.of(plain)));
        gateway.refresh("[]");
        gateway.apply(GsonUtils.getGson().toJson(List.of(plain)));
        gateway.apply(latest);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
    }

    @Test
    void tenantCohortsAreStableAndUntrustedOnlineEvidenceCannotPromote() {
        PromptManifest first = freeze(A, "v1", 0);
        PromptManifest second = freeze(A, "v2", 1);
        String oldReceipt = offline(A, first);
        String receipt = offline(A, second);
        final PromptRegistryService.History stable = action(A, "PUBLISH", "v1", 0, oldReceipt, null, 0);
        assertThrows(IllegalArgumentException.class, () -> action(A, "CANARY", "v2", stable.generation(), receipt, null, 5000));
        PromptRegistryService.History started = action(A, "CANARY", "v2", stable.generation(), receipt, null, 1000);
        PromptReleaseSnapshot.Release canary = sync.snapshot(NS).find("a", "support");
        long start = canary.startedAt();
        actor.set("evaluator");
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(A, receipt(second, new PromptEvaluation.Window("online", started.generation(), start, start), 80)));
        assertThrows(IllegalArgumentException.class, () -> registry.submitEvidence(A, receipt(second, new PromptEvaluation.Window("online", stable.generation(), start, start + 1), 80)));
        assertThrows(IllegalArgumentException.class, () -> action(A, "PROMOTE", "v2", started.generation(), receipt, receipt, 0));
        Set<String> chosen = new java.util.HashSet<>();
        for (int i = 0; i < 100; i++) {
            String subject = "cohort-" + i;
            String selected = canary.select(subject).identity().promptVersion();
            assertEquals(selected, sync.snapshot(NS).find("a", "support").select(subject).identity().promptVersion());
            chosen.add(selected);
        }
        assertEquals(Set.of("v1", "v2"), chosen);
    }

    @Test
    void concurrentTenantReleasesEitherCommitOrRetryWithoutLosingTheOtherTenant() throws Exception {
        PromptManifest first = freeze(A, "v1", 0);
        PromptManifest second = freeze(B, "v1", 0);
        var commands = Map.of(A, command("PUBLISH", "v1", 0, offline(A, first), null, 0), B, command("PUBLISH", "v1", 0, offline(B, second), null, 0));
        java.util.concurrent.CountDownLatch start = new java.util.concurrent.CountDownLatch(1);
        var executor = java.util.concurrent.Executors.newFixedThreadPool(2);
        try {
            var one = executor.submit(() -> publishConcurrently(A, commands.get(A), start));
            var two = executor.submit(() -> publishConcurrently(B, commands.get(B), start));
            start.countDown();
            one.get(10, java.util.concurrent.TimeUnit.SECONDS);
            two.get(10, java.util.concurrent.TimeUnit.SECONDS);
        } finally {
            executor.shutdownNow();
        }
        Gateway gateway = new Gateway();
        PluginData current = PluginData.builder().id("52").name("aiPrompt").namespaceId(NS).enabled(true).sort(170).build();
        sync.project(current);
        gateway.refresh(GsonUtils.getGson().toJson(List.of(current)));
        assertEquals("a-v1 Alice", text(gateway.body("ann", CHAT)));
        assertEquals("b-v1 Alice", text(gateway.body("bob", CHAT)));
    }

    private PromptRegistryService.History publishConcurrently(final PromptRegistryService.Scope scope, final PromptRegistryService.Command command,
                                     final java.util.concurrent.CountDownLatch start) throws Exception {
        try (MockedStatic<SessionUtil> publisher = mockStatic(SessionUtil.class)) {
            publisher.when(SessionUtil::visitorId).thenReturn("publisher");
            start.await();
            try {
                return tx.execute(status -> registry.release(scope, command));
            } catch (ResponseStatusException conflict) {
                assertEquals(HttpStatus.CONFLICT, conflict.getStatusCode());
                return tx.execute(status -> registry.release(scope, command));
            }
        }
    }

    @Test
    void rollbackUsesTheCurrentCallerCredentialAndCannotRestoreRevokedAccess() {
        PromptManifest stable = freeze(A, "r1", 0);
        PromptManifest replacement = freeze(A, "r2", 1);
        PromptManifest unpublished = freeze(A, "r3", 2);
        String stableReceipt = offline(A, stable);
        String replacementReceipt = offline(A, replacement);
        String unpublishedReceipt = offline(A, unpublished);
        PromptRegistryService.History initial = action(A, "PUBLISH", "r1", 0, stableReceipt, null, 0);
        Gateway gateway = new Gateway();
        gateway.refresh(frames.get(frames.size() - 1));
        String requestBody = CHAT.replace("\"tool\"", "\"user\"").replace("{\\\"id\\\":1}", "hello");
        try (PromptRegistryUpstream upstream = new PromptRegistryUpstream(true)) {
            upstream.setCallerCredential("original-route-key", true);
            assertEquals(200, sendAsAuthorizedCaller(gateway, upstream, requestBody.replace("Alice", "Before")));
            PromptRegistryService.History canary = action(A, "CANARY", "r2", initial.generation(), replacementReceipt, null, 1000);
            long start = sync.snapshot(NS).find("a", "support").startedAt();
            actor.set("evaluator");
            String online = registry.submitEvidence(A, receipt(replacement, new PromptEvaluation.Window("online", canary.generation(), start, now.get()), 80));
            PromptRegistryService.History promoted = action(A, "PROMOTE", "r2", canary.generation(), replacementReceipt, online, 0);
            gateway.apply(frames.get(frames.size() - 1));
            assertEquals("r2", gateway.version("ann"));
            int publications = frames.size();
            ResponseStatusException denied = assertThrows(ResponseStatusException.class,
                    () -> action(A, "ROLLBACK", "r3", promoted.generation(), unpublishedReceipt, null, 0));
            assertEquals(HttpStatus.NOT_FOUND, denied.getStatusCode());
            assertEquals(publications, frames.size());

            upstream.setCallerCredential("current-route-key", true);
            action(A, "ROLLBACK", "r1", promoted.generation(), stableReceipt, null, 0);
            gateway.apply(frames.get(frames.size() - 1));
            assertEquals("r1", gateway.version("ann"));
            assertEquals(200, sendAsAuthorizedCaller(gateway, upstream, requestBody));
            assertEquals("a-r1 Alice", text(upstream.received().get(1)));
            assertEquals(List.of("Bearer original-route-key", "Bearer current-route-key"), upstream.authorizations());

            // Repeat the successful request after revocation: even a cached answer requires an active mapping.
            upstream.setCallerCredential("current-route-key", false);
            assertEquals(401, sendAsAuthorizedCaller(gateway, upstream, requestBody));
            assertEquals(2, upstream.received().size());
        }
    }

    private static int sendAsAuthorizedCaller(final Gateway gateway, final PromptRegistryUpstream upstream, final String body) {
        ServerWebExchange exchange = gateway.exchange("ann", body).mutate()
                .request(request -> request.header(Constants.X_API_KEY, PromptRegistryUpstream.CALLER_KEY)).build();
        gateway.run(exchange, upstream::forward).block();
        return exchange.getResponse().getStatusCode().value();
    }

    @Test
    void httpLongPollingReconcilesFullBatchesAfterAConnectionFailure(final @TempDir Path temp) {
        PromptManifest first = freeze(A, "v1", 0);
        PromptManifest next = freeze(A, "v2", 1);
        String firstReceipt = offline(A, first);
        String nextReceipt = offline(A, next);
        PluginData other = PluginData.builder().id("other").name("other").enabled(true).sort(1).namespaceId(NS).build();
        AtomicReference<PluginData> replay = new AtomicReference<>();
        try (PromptRegistryHttpPull http = new PromptRegistryHttpPull(NS, temp, () -> List.of(other,
                Objects.requireNonNullElseGet(replay.get(), this::projectedPrompt)))) {
            app.getBeanFactory().registerSingleton("http", http);
            dispatcher.afterPropertiesSet();
            new WebsocketCollector().onClose(peer);
            assertThrows(ResponseStatusException.class, () -> action(A, "PUBLISH", "v1", 0, firstReceipt, null, 0));
            policies.setConfirmedNonWebsocketNamespaces(Set.of(NS));
            final PromptRegistryService.History initial = action(A, "PUBLISH", "v1", 0, firstReceipt, null, 0);
            final PluginData oldPrompt = projectedPrompt();
            Gateway gateway = new Gateway();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
            http.connect(gateway.subscriber);
            http.awaitCurrentBatch();
            assertEquals("v1", gateway.version("ann"));

            // An unrelated plugin changes the full group digest; the prompt generation remains the same.
            other.setSort(2);
            http.changePlugin(other);
            http.awaitCurrentBatch();
            assertEquals("v1", gateway.version("ann"));
            http.disconnectFetches();
            PromptRegistryService.History canary = action(A, "CANARY", "v2", initial.generation(), nextReceipt, null, 1000);
            http.awaitFailedFetch();
            long start = sync.snapshot(NS).find("a", "support").startedAt();
            actor.set("evaluator");
            String online = registry.submitEvidence(A, receipt(next, new PromptEvaluation.Window("online", canary.generation(), start, now.get()), 80));
            final PromptRegistryService.History promoted = action(A, "PROMOTE", "v2", canary.generation(), nextReceipt, online, 0);
            assertEquals("v1", gateway.version("ann"));
            http.restoreFetches();
            http.awaitCurrentBatch();
            assertEquals("v2", gateway.version("ann"));

            // A later HTTP group cursor can contain an earlier release generation.
            replay.set(oldPrompt);
            other.setSort(3);
            http.changePlugin(other);
            http.awaitCurrentBatch();
            assertEquals("v2", gateway.version("ann"));
            replay.set(null);
            action(A, "WITHDRAW", null, promoted.generation(), null, null, 0);
            http.awaitCurrentBatch();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, gateway.status("ann", CHAT));
        }
    }

    private PluginData projectedPrompt() {
        PluginData plugin = PluginData.builder().id("52").name("aiPrompt").namespaceId(NS).enabled(true).sort(170).build();
        sync.project(plugin);
        return plugin;
    }

    private PromptManifest stored(final PromptRegistryService.Scope scope, final String version) {
        return ((PromptRegistryStore.Entry) registry.read(scope, "version", version)).as(PromptManifest.class);
    }

    private PromptManifest freeze(final PromptRegistryService.Scope scope, final String version, final int revision) {
        return freeze(scope, version, revision, scope.tenant() + "-" + version + " ${name}");
    }

    private PromptManifest freeze(final PromptRegistryService.Scope scope, final String version, final int revision, final String systemPrompt) {
        actor.set("editor");
        PromptManifest.Definition definition = new PromptManifest.Definition(systemPrompt,
                Map.of("name", new PromptManifest.Variable("string", 32)), new PromptManifest.Target("support", "family", Set.of("model-1"), DEPS, CONFIG));
        registry.draft(scope, new PromptRegistryService.Draft(revision, definition));
        return registry.freeze(scope, new PromptRegistryService.Freeze(version, revision + 1, "exercise rollout"));
    }

    private String offline(final PromptRegistryService.Scope scope, final PromptManifest manifest) {
        actor.set("evaluator");
        return registry.submitEvidence(scope, receipt(manifest, offlineWindow(), 80));
    }

    private PromptEvaluation.Window offlineWindow() {
        long end = now.get();
        return new PromptEvaluation.Window("offline", 0, end - 20, end);
    }

    private PromptEvaluation receipt(final PromptManifest manifest, final PromptEvaluation.Window window, final int samples) {
        PromptEvaluation.Binding binding = new PromptEvaluation.Binding(manifest.identity(), manifest.digest(), "eval-1", CONFIG, "policy-1");
        PromptEvaluation.Measures measures = new PromptEvaluation.Measures(samples, 9900, 10000, 100, 10);
        try {
            Signature signature = Signature.getInstance("Ed25519");
            signature.initSign(signer.getPrivate());
            signature.update(new PromptEvaluation(binding, window, measures, "").signedBytes());
            return new PromptEvaluation(binding, window, measures, Base64.getEncoder().encodeToString(signature.sign()));
        } catch (java.security.GeneralSecurityException ex) {
            throw new AssertionError(ex);
        }
    }

    private PromptRegistryService.History action(final PromptRegistryService.Scope scope, final String type, final String version,
                                                final long expected, final String offline, final String online, final int points) {
        actor.set("publisher");
        return tx.execute(status -> registry.release(scope, command(type, version, expected, offline, online, points)));
    }

    private PromptRegistryService.Command command(final String type, final String version, final long expected, final String offline,
                                                 final String online, final int points) {
        return new PromptRegistryService.Command(PromptRegistryService.Operation.valueOf(type), expected, UUID.randomUUID().toString(), "exercise release",
                new PromptRegistryService.Target(version, offline, online, points));
    }

    private static String text(final String body) {
        return JsonParser.parseString(body).getAsJsonObject().getAsJsonArray("messages").get(0).getAsJsonObject().get("content").getAsString();
    }

    private static final class Gateway extends AiPromptPlugin {
        private final PluginDataHandler wire;

        private final CommonPluginDataSubscriber subscriber;

        private Gateway() {
            this(new PromptGatewayRegistry(Map.of(NS, Map.of("ann", "a", "bob", "b"))));
        }

        private Gateway(final PromptGatewayRegistry registry) {
            super(ServerCodecConfigurer.create().getReaders(), registry);
            subscriber = new CommonPluginDataSubscriber(List.of(new AiPromptPluginDataHandler(registry)), event -> { },
                    new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
            wire = new PluginDataHandler(subscriber);
        }

        void apply(final String frame) {
            wire.handle(frame, "UPDATE");
        }

        void delete(final String frame) {
            wire.handle(frame, "DELETE");
        }

        void refresh(final String frame) {
            wire.handleSnapshot(frame, NS);
        }

        ServerWebExchange exchange(final String subject, final String body) {
            return MockServerWebExchange.from(MockServerHttpRequest.post("/v1/chat/completions").header("X-Tenant", "a")
                    .contentType(MediaType.APPLICATION_JSON).body(body)).mutate().principal(Mono.just(() -> subject)).build();
        }

        Mono<Void> run(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return doExecute(exchange, chain, null, RuleData.builder().id("rule").namespaceId(NS).handle("{\"registryAlias\":\"support\"}").build());
        }

        AiPromptRequestFacts routedFacts(final String subject) {
            AtomicReference<ServerWebExchange> forwarded = new AtomicReference<>();
            execute(exchange(subject, CHAT), downstream -> {
                forwarded.set(downstream);
                return downstream.getResponse().setComplete();
            }).block();
            assertNotNull(forwarded.get());
            return forwarded.get().getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE);
        }

        String body(final String subject, final String original) {
            AtomicReference<String> sent = new AtomicReference<>();
            run(exchange(subject, original), changed -> ServerRequest.create(changed, ServerCodecConfigurer.create().getReaders()).bodyToMono(String.class).doOnNext(sent::set).then()).block();
            return sent.get();
        }

        String version(final String subject) {
            ServerWebExchange exchange = exchange(subject, CHAT);
            run(exchange, changed -> Mono.empty()).block();
            AiPromptRequestFacts facts = exchange.getAttribute(AiPromptRequestFacts.EXCHANGE_ATTRIBUTE);
            assertNotNull(facts);
            return facts.revision().promptVersion();
        }

        HttpStatus status(final String subject, final String original) {
            ServerWebExchange exchange = exchange(subject, original);
            run(exchange, changed -> Mono.error(new AssertionError("Invalid request was forwarded"))).block();
            return HttpStatus.valueOf(exchange.getResponse().getStatusCode().value());
        }
    }
}
