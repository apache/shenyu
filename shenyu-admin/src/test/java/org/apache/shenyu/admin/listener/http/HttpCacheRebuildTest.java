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

package org.apache.shenyu.admin.listener.http;

import com.zaxxer.hikari.HikariConfig;
import com.zaxxer.hikari.HikariDataSource;
import jakarta.servlet.AsyncContext;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.listener.ConfigDataCache;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.listener.DataChangedEventDispatcher;
import org.apache.shenyu.admin.listener.DataChangedListener;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.admin.service.RuleService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.h2.jdbcx.JdbcDataSource;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.support.TransactionTemplate;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Queue;
import java.util.UUID;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Exercise committed independent events against H2, the real dispatcher and the HTTP cache.
 */
class HttpCacheRebuildTest {

    private static final long REBUILD_TIMEOUT_SECONDS = 5L;

    private TestListener listener;

    private JdbcTemplate jdbc;

    private TransactionTemplate transactions;

    private DataChangedEventDispatcher dispatcher;

    private DataChangedListener otherListener;

    private Queue<Runnable> tasks;

    private final AtomicInteger queries = new AtomicInteger();

    @BeforeEach
    void setUp() {
        JdbcDataSource source = new JdbcDataSource();
        source.setURL("jdbc:h2:mem:" + UUID.randomUUID() + ";DB_CLOSE_DELAY=-1");
        jdbc = new JdbcTemplate(source);
        jdbc.execute("CREATE TABLE test_rule (id VARCHAR PRIMARY KEY, namespace_id VARCHAR, name VARCHAR)");
        transactions = new TransactionTemplate(new DataSourceTransactionManager(source));
        HttpSyncProperties properties = new HttpSyncProperties();
        properties.setCacheRebuildWindow(Duration.ofMillis(10));
        listener = new TestListener(properties);
        listener.clearCache();
        HttpCacheRebuildCoordinator original = (HttpCacheRebuildCoordinator) ReflectionTestUtils.getField(listener, "cacheRebuildCoordinator");
        original.close();
        ScheduledExecutorService executor = mock(ScheduledExecutorService.class);
        tasks = new ConcurrentLinkedQueue<>();
        doAnswer(invocation -> {
            tasks.add(invocation.getArgument(0));
            return null;
        }).when(executor).schedule(any(Runnable.class), eq(10L), eq(TimeUnit.MILLISECONDS));
        ReflectionTestUtils.setField(listener, "cacheRebuildCoordinator", new HttpCacheRebuildCoordinator(executor, 10, 2));
        RuleService rules = mock(RuleService.class);
        when(rules.listAllByNamespaceId(anyString())).thenAnswer(invocation -> {
            queries.incrementAndGet();
            return readRules(invocation.getArgument(0));
        });
        ReflectionTestUtils.setField(listener, "ruleService", rules);
        SelectorService selectors = mock(SelectorService.class);
        when(selectors.listAllByNamespaceId(anyString())).thenReturn(Collections.emptyList());
        ReflectionTestUtils.setField(listener, "selectorService", selectors);
        otherListener = mock(DataChangedListener.class);
        dispatcher = new DataChangedEventDispatcher(mock(ApplicationContext.class));
        ReflectionTestUtils.setField(dispatcher, "clusterProperties", new ClusterProperties());
        ReflectionTestUtils.setField(dispatcher, "listeners", List.of(listener, otherListener));
    }

    @AfterEach
    void tearDown() {
        listener.destroy();
        listener.clearCache();
        jdbc.execute("SHUTDOWN");
    }

    @Test
    void independentConcurrentCommitsCoalesceWithoutDroppingEvents() throws Exception {
        ExecutorService writers = Executors.newFixedThreadPool(4);
        try {
            List<Future<?>> commits = new ArrayList<>();
            for (int index = 0; index < 40; index++) {
                String id = String.valueOf(index);
                commits.add(writers.submit(() -> commit(id, "a", "committed")));
            }
            for (Future<?> commit : commits) {
                commit.get(10, TimeUnit.SECONDS);
            }
        } finally {
            writers.shutdownNow();
        }
        assertEquals(0, queries.get());
        assertEquals(1, tasks.size());
        assertEquals(40, listener.callbacks.size());
        tasks.remove().run();
        assertEquals(1, queries.get());
        assertEquals(1, listener.serializations.get());
        assertEquals(40, listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().size());
        verify(otherListener, org.mockito.Mockito.times(40)).onRuleChanged(any(), eq(DataEventTypeEnum.UPDATE), any());
    }

    @Test
    void rollbackNeverSchedulesOrPublishesUncommittedData() {
        transactions.executeWithoutResult(status -> {
            jdbc.update("INSERT INTO test_rule VALUES (?, ?, ?)", "1", "a", "rolled-back");
            event(rule("1", "a", "rolled-back"), DataEventTypeEnum.UPDATE);
            assertTrue(tasks.isEmpty());
            assertEquals(0, queries.get());
            status.setRollbackOnly();
        });
        assertTrue(tasks.isEmpty());
        assertTrue(listener.callbacks.isEmpty());
        verify(otherListener, never()).onRuleChanged(any(), any(), any());
        commit("2", "a", "committed");
        tasks.remove().run();
        assertEquals("committed", ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().get(0)).getName());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void onlyCommittedDeleteDuringCoalescedReadTriggersAnotherRebuild(final boolean rollback) throws Exception {
        final String namespace = "in-flight";
        final String id = "pending-rule";
        final String name = "before-delete";
        final CountDownLatch snapshotRead = new CountDownLatch(1);
        final CountDownLatch releaseRead = new CountDownLatch(1);
        final RuleService rules = mock(RuleService.class);
        when(rules.listAllByNamespaceId(namespace)).thenAnswer(invocation -> {
            // Keep the first rebuild in flight with a snapshot taken before the delete.
            final List<RuleData> snapshot = readRules(namespace);
            snapshotRead.countDown();
            awaitLatch(releaseRead);
            return snapshot;
        });
        ReflectionTestUtils.setField(listener, "ruleService", rules);
        commit(id, namespace, name);
        final ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            final Future<?> first = worker.submit(tasks.remove());
            awaitLatch(snapshotRead);
            transactions.executeWithoutResult(status -> {
                assertEquals(1, jdbc.update("DELETE FROM test_rule WHERE id = ?", id));
                event(rule(id, namespace, name), DataEventTypeEnum.DELETE);
                assertEquals(List.of(DataEventTypeEnum.UPDATE), listener.callbacks);
                if (rollback) {
                    status.setRollbackOnly();
                }
            });
            assertTrue(tasks.isEmpty());
            releaseRead.countDown();
            first.get(REBUILD_TIMEOUT_SECONDS, TimeUnit.SECONDS);
        } finally {
            releaseRead.countDown();
            worker.shutdownNow();
        }
        if (rollback) {
            assertTrue(tasks.isEmpty());
            assertEquals(List.of(DataEventTypeEnum.UPDATE), listener.callbacks);
            assertEquals(name, ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, namespace).getData().get(0)).getName());
            return;
        }
        assertEquals(List.of(DataEventTypeEnum.UPDATE, DataEventTypeEnum.DELETE), listener.callbacks);
        assertEquals(1, tasks.size());
        tasks.remove().run();
        assertTrue(tasks.isEmpty());
        assertTrue(listener.fetchConfig(ConfigGroupEnum.RULE, namespace).getData().isEmpty());
    }

    @Test
    void deleteThenUpdateUsesAuthoritativeSnapshotAndEmptyGroup() {
        commit("1", "a", "first");
        tasks.remove().run();
        transactions.executeWithoutResult(status -> {
            jdbc.update("DELETE FROM test_rule WHERE id = '1'");
            event(rule("1", "a", "first"), DataEventTypeEnum.DELETE);
        });
        commit("1", "a", "replacement");
        tasks.remove().run();
        assertEquals("replacement", ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().get(0)).getName());
        transactions.executeWithoutResult(status -> {
            jdbc.update("DELETE FROM test_rule");
            event(rule("1", "a", "replacement"), DataEventTypeEnum.DELETE);
        });
        tasks.remove().run();
        assertTrue(listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().isEmpty());
        assertEquals(List.of(DataEventTypeEnum.UPDATE, DataEventTypeEnum.DELETE, DataEventTypeEnum.UPDATE, DataEventTypeEnum.DELETE), listener.callbacks);
    }

    @Test
    void namespacesGroupsAndCapacityFallbackRemainIndependent() {
        commit("1", "a", "a");
        commit("2", "b", "b");
        SelectorData selector = new SelectorData();
        selector.setNamespaceId("a");
        listener.onSelectorChanged(List.of(selector), DataEventTypeEnum.UPDATE);
        // Both pending slots are occupied. The new selector key rebuilds on the caller.
        assertTrue(listener.fetchConfig(ConfigGroupEnum.SELECTOR, "a").getData().isEmpty());
        assertEquals(2, tasks.size());
        tasks.remove().run();
        tasks.remove().run();
        assertEquals("a", ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().get(0)).getName());
        assertEquals("b", ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, "b").getData().get(0)).getName());
    }

    @Test
    void firstUnchangedResyncKeepsAnAlreadyCurrentClientWaiting() throws Exception {
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            listener.seedCache(group, "a");
        }
        commit("1", "a", "same");
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);

        final AsyncContext waiting = currentClient("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        event(rule("1", "a", "same"), DataEventTypeEnum.UPDATE);
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting, never()).complete();

        commit("2", "a", "next");
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting).complete();
    }

    @Test
    void unchangedPluginNotificationKeepsClientListeningForTheNextRule() throws Exception {
        AsyncContext waiting = client("a");
        scheduler().submit(listener.new DataChangeTask(ConfigGroupEnum.PLUGIN, "a")).get(5, TimeUnit.SECONDS);
        verify(waiting, never()).complete();
        commit("1", "a", "new-route");
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting).complete();
        assertTrue(((MockHttpServletResponse) waiting.getResponse()).getContentAsString().contains("RULE"));
    }

    @Test
    void delayedNotificationOnlyWakesClientsMissingThePublishedGroup() throws Exception {
        final AsyncContext behind = client("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        listener.updateCache(ConfigGroupEnum.RULE, () -> List.of(rule("1", "a", "new-route")), "a");
        AsyncContext current = currentClient("a");
        scheduler().submit(listener.new DataChangeTask(ConfigGroupEnum.RULE, "a")).get(5, TimeUnit.SECONDS);
        verify(behind).complete();
        verify(current, never()).complete();
        assertEquals(1, listener.getClientsMap().get("a").size());
    }

    @Test
    void unchangedDigestPreservesVersion() {
        commit("1", "a", "same");
        tasks.remove().run();
        ConfigDataCache before = listener.cached("a");
        event(rule("1", "a", "same"), DataEventTypeEnum.UPDATE);
        tasks.remove().run();
        assertSame(before, listener.cached("a"));
    }

    @Test
    void genuineChangeQueuedBeforeUnchangedResyncStillWakesLongPoll() throws Exception {
        final AsyncContext client = client("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        CountDownLatch schedulerBlocked = new CountDownLatch(1);
        CountDownLatch releaseScheduler = new CountDownLatch(1);
        scheduler().execute(() -> {
            schedulerBlocked.countDown();
            try {
                releaseScheduler.await();
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
        });
        assertTrue(schedulerBlocked.await(5, TimeUnit.SECONDS));

        commit("1", "a", "same");
        tasks.remove().run();
        event(rule("1", "a", "same"), DataEventTypeEnum.UPDATE);
        tasks.remove().run();

        releaseScheduler.countDown();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(client).complete();
    }

    @Test
    void unchangedReSyncKeepsCoalescedLongPollWaitingForTheNextChange() throws Exception {
        final AsyncContext client = client("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        commit("1", "a", "same");
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(client).complete();

        final AsyncContext waiting = currentClient("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        event(rule("1", "a", "same"), DataEventTypeEnum.UPDATE);
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting, never()).complete();

        commit("2", "a", "next");
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting).complete();
    }

    @Test
    void unchangedReSyncKeepsSynchronousLongPollWaitingForTheNextChange() throws Exception {
        ((HttpCacheRebuildCoordinator) ReflectionTestUtils.getField(listener, "cacheRebuildCoordinator")).close();
        ReflectionTestUtils.setField(listener, "cacheRebuildCoordinator", null);

        final AsyncContext client = client("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        commit("1", "a", "same");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(client).complete();

        final AsyncContext waiting = currentClient("a");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        event(rule("1", "a", "same"), DataEventTypeEnum.UPDATE);
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting, never()).complete();

        commit("2", "a", "next");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(waiting).complete();
    }

    @Test
    void disabledModeStillRebuildsSynchronouslyPerEvent() {
        disableCoalescing();
        commit("1", "a", "first");
        commit("2", "a", "second");
        assertEquals(2, queries.get());
        assertEquals(2, listener.serializations.get());
        assertEquals(2, listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().size());
        assertTrue(tasks.isEmpty());
    }

    @Test
    void commitRacingShutdownRebuildsSynchronouslyWithoutFailingTheCommit() {
        listener.destroy();
        commit("1", "a", "after-shutdown");
        assertTrue(tasks.isEmpty());
        assertEquals(1, queries.get());
        assertEquals("after-shutdown", ((RuleData) listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().get(0)).getName());
        assertEquals(List.of(DataEventTypeEnum.UPDATE), listener.callbacks);
    }

    @Test
    void configuredWorkerThreadsSizeTheRebuildExecutor() {
        HttpSyncProperties properties = new HttpSyncProperties();
        properties.setCacheRebuildWindow(Duration.ofMillis(10));
        properties.setCacheRebuildThreads(3);
        TestListener sized = new TestListener(properties);
        try {
            HttpCacheRebuildCoordinator coordinator = (HttpCacheRebuildCoordinator) ReflectionTestUtils.getField(sized, "cacheRebuildCoordinator");
            assertEquals(3, ((java.util.concurrent.ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(coordinator, "executor")).getCorePoolSize());
        } finally {
            sized.destroy();
        }
    }

    @Test
    void longPollIsWokenOnlyAfterPublicationAndOnlyForItsNamespace() throws Exception {
        AsyncContext client = client("a");
        final AsyncContext other = client("b");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        commit("1", "a", "visible-before-notification");
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(client, never()).complete();
        tasks.remove().run();
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(client).complete();
        verify(other, never()).complete();
        assertTrue(((MockHttpServletResponse) client.getResponse()).getContentAsString().contains("RULE"));
        assertEquals(1, listener.fetchConfig(ConfigGroupEnum.RULE, "a").getData().size());
    }

    private AsyncContext client(final String namespace) {
        AsyncContext context = mock(AsyncContext.class);
        when(context.getRequest()).thenReturn(requestWithCurrentConfig(namespace));
        when(context.getResponse()).thenReturn(new MockHttpServletResponse());
        scheduler().execute(listener.new LongPollingClient(context, "127.0.0.1", 30000, namespace));
        return context;
    }

    private MockHttpServletRequest requestWithCurrentConfig(final String namespace) {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setParameter("namespaceId", namespace);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            listener.seedCache(group, namespace);
            request.setParameter(group.name(), "seed,0");
        }
        return request;
    }

    private AsyncContext currentClient(final String namespace) {
        AsyncContext context = mock(AsyncContext.class);
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setParameter("namespaceId", namespace);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            ConfigDataCache cache = listener.cacheOf(group, namespace);
            request.setParameter(group.name(), cache.getMd5() + "," + cache.getLastModifyTime());
        }
        when(context.getRequest()).thenReturn(request);
        when(context.getResponse()).thenReturn(new MockHttpServletResponse());
        scheduler().execute(listener.new LongPollingClient(context, "127.0.0.1", 30000, namespace));
        return context;
    }

    @ParameterizedTest
    @CsvSource({"false, false", "true, false", "false, true", "true, true"})
    void registrationRechecksChangesPublishedAfterTheInitialComparison(final boolean coalescing, final boolean clientClockAhead) throws Exception {
        if (!coalescing) {
            disableCoalescing();
        }
        MockHttpServletRequest request = spy(requestWithCurrentConfig("a"));
        if (clientClockAhead) {
            long clientModifyTime = System.currentTimeMillis() + TimeUnit.MINUTES.toMillis(2);
            request.setParameter(ConfigGroupEnum.RULE.name(), "seed," + clientModifyTime);
        }
        NamespacePluginService namespacePlugins = mock(NamespacePluginService.class);
        when(namespacePlugins.listAll("a")).thenThrow(new IllegalStateException("namespace refresh unavailable"));
        ReflectionTestUtils.setField(listener, "namespacePluginService", namespacePlugins);
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext context = mock(AsyncContext.class);
        when(context.getRequest()).thenReturn(request);
        when(context.getResponse()).thenReturn(response);
        doAnswer(invocation -> {
            commit("1", "a", "changed-before-registration");
            if (coalescing) {
                tasks.remove().run();
            }
            return context;
        }).when(request).startAsync();

        listener.doLongPolling(request, response);
        scheduler().submit(() -> { }).get(5, TimeUnit.SECONDS);
        verify(context).complete();
        assertTrue(response.getContentAsString().contains("RULE"));
        verifyNoInteractions(namespacePlugins);
    }

    private void disableCoalescing() {
        ((HttpCacheRebuildCoordinator) ReflectionTestUtils.getField(listener, "cacheRebuildCoordinator")).close();
        ReflectionTestUtils.setField(listener, "cacheRebuildCoordinator", null);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void defaultModeDoesNotPublishOlderRulesAfterANewerSnapshot(final boolean restoreOriginalSnapshot) throws Exception {
        final String namespace = "out-of-order";
        final TestListener synchronous = new TestListener(new HttpSyncProperties());
        final CountDownLatch olderRead = new CountDownLatch(1);
        final CountDownLatch releaseOlder = new CountDownLatch(1);
        final RuleService rules = mock(RuleService.class);
        when(rules.listAllByNamespaceId(namespace)).thenAnswer(invocation -> {
            List<RuleData> read = readRules(namespace);
            if (read.size() == 1) {
                olderRead.countDown();
                awaitLatch(releaseOlder);
            }
            return read;
        });
        ReflectionTestUtils.setField(synchronous, "ruleService", rules);
        ReflectionTestUtils.setField(dispatcher, "listeners", List.of(synchronous, otherListener));
        final ConfigData<?> initial = synchronous.fetchConfig(ConfigGroupEnum.RULE, namespace);

        ExecutorService writer = Executors.newSingleThreadExecutor();
        try {
            final Future<?> earlier = writer.submit(() -> commit("1", namespace, "first"));
            assertTrue(olderRead.await(5, TimeUnit.SECONDS));
            if (restoreOriginalSnapshot) {
                transactions.executeWithoutResult(status -> {
                    jdbc.update("DELETE FROM test_rule WHERE id = ?", "1");
                    event(rule("1", namespace, "first"), DataEventTypeEnum.DELETE);
                });
            } else {
                commit("2", namespace, "second");
            }
            final ConfigData<?> newer = synchronous.fetchConfig(ConfigGroupEnum.RULE, namespace);
            assertEquals(restoreOriginalSnapshot ? 0 : 2, newer.getData().size());
            if (restoreOriginalSnapshot) {
                assertEquals(initial.getMd5(), newer.getMd5());
                assertEquals(initial.getLastModifyTime(), newer.getLastModifyTime());
            }
            releaseOlder.countDown();
            earlier.get(5, TimeUnit.SECONDS);
            assertEquals(newer.getMd5(), synchronous.fetchConfig(ConfigGroupEnum.RULE, namespace).getMd5());
            assertEquals(2, synchronous.callbacks.size());
        } finally {
            releaseOlder.countDown();
            writer.shutdownNow();
            synchronous.destroy();
        }
    }

    @Test
    void coldFetchDoesNotDeadlockSynchronousAfterCommitOnSaturatedPool() throws Exception {
        HikariConfig hikariConfig = new HikariConfig();
        hikariConfig.setJdbcUrl("jdbc:h2:mem:" + UUID.randomUUID() + ";DB_CLOSE_DELAY=-1");
        hikariConfig.setMaximumPoolSize(1);
        hikariConfig.setConnectionTimeout(1000);
        try (HikariDataSource poolDataSource = new HikariDataSource(hikariConfig)) {
            JdbcTemplate pooledJdbc = new JdbcTemplate(poolDataSource);
            pooledJdbc.execute("CREATE TABLE test_rule (id VARCHAR PRIMARY KEY, namespace_id VARCHAR, name VARCHAR)");
            pooledJdbc.execute("CREATE TABLE test_app_auth (id VARCHAR PRIMARY KEY, namespace_id VARCHAR)");
            TransactionTemplate pooledTransactions = new TransactionTemplate(new DataSourceTransactionManager(poolDataSource));

            String namespaceId = "ns-saturated-pool";
            TestListener syncListener = new TestListener(new HttpSyncProperties());
            syncListener.clearCache();

            CountDownLatch txHoldingConnection = new CountDownLatch(1);
            CountDownLatch coldFetchInsideLock = new CountDownLatch(1);

            RuleService pooledRules = mock(RuleService.class);
            when(pooledRules.listAllByNamespaceId(namespaceId)).thenAnswer(invocation ->
                    pooledJdbc.query("SELECT id, namespace_id, name FROM test_rule WHERE namespace_id = ? ORDER BY id",
                            (row, index) -> rule(row.getString("id"), row.getString("namespace_id"), row.getString("name")),
                            namespaceId));
            AppAuthService pooledAppAuth = mock(AppAuthService.class);
            when(pooledAppAuth.listAllByNamespaceId(namespaceId)).thenAnswer(invocation -> {
                coldFetchInsideLock.countDown();
                pooledJdbc.queryForList("SELECT id FROM test_app_auth WHERE namespace_id = ?", String.class, namespaceId);
                return Collections.emptyList();
            });
            ReflectionTestUtils.setField(syncListener, "ruleService", pooledRules);
            ReflectionTestUtils.setField(syncListener, "appAuthService", pooledAppAuth);

            DataChangedEventDispatcher syncDispatcher = new DataChangedEventDispatcher(mock(ApplicationContext.class));
            ReflectionTestUtils.setField(syncDispatcher, "clusterProperties", new ClusterProperties());
            ReflectionTestUtils.setField(syncDispatcher, "listeners", List.of(syncListener));

            ExecutorService executor = Executors.newSingleThreadExecutor();
            try {
                final Future<ConfigData<?>> coldFetchFuture = executor.submit(() -> {
                    assertTrue(txHoldingConnection.await(5, TimeUnit.SECONDS));
                    return syncListener.fetchConfig(ConfigGroupEnum.APP_AUTH, namespaceId);
                });

                pooledTransactions.executeWithoutResult(status -> {
                    pooledJdbc.update("INSERT INTO test_rule VALUES (?, ?, ?)", "1", namespaceId, "committed-rule");
                    syncDispatcher.onApplicationEvent(new DataChangedEvent(ConfigGroupEnum.RULE, DataEventTypeEnum.CREATE,
                            List.of(rule("1", namespaceId, "committed-rule"))));
                    txHoldingConnection.countDown();
                    awaitLatch(coldFetchInsideLock);
                });

                ConfigData<?> authConfig = coldFetchFuture.get(5, TimeUnit.SECONDS);
                ConfigData<?> ruleConfig = syncListener.fetchConfig(ConfigGroupEnum.RULE, namespaceId);
                assertTrue(authConfig.getData().isEmpty());
                assertEquals(1, ruleConfig.getData().size());
                assertEquals("committed-rule", ((RuleData) ruleConfig.getData().get(0)).getName());
            } finally {
                executor.shutdownNow();
                syncListener.destroy();
                syncListener.clearCache();
            }
        }
    }

    private void awaitLatch(final CountDownLatch latch) {
        try {
            assertTrue(latch.await(5, TimeUnit.SECONDS));
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException(ex);
        }
    }

    private ScheduledExecutorService scheduler() {
        return (ScheduledExecutorService) ReflectionTestUtils.getField(listener, "scheduler");
    }

    private List<RuleData> readRules(final String namespaceId) {
        return jdbc.query("SELECT id, namespace_id, name FROM test_rule WHERE namespace_id = ? ORDER BY id",
                (row, index) -> rule(row.getString("id"), row.getString("namespace_id"), row.getString("name")), namespaceId);
    }

    private void commit(final String id, final String namespace, final String name) {
        transactions.executeWithoutResult(status -> {
            jdbc.update("INSERT INTO test_rule VALUES (?, ?, ?)", id, namespace, name);
            event(rule(id, namespace, name), DataEventTypeEnum.UPDATE);
        });
    }

    private void event(final RuleData rule, final DataEventTypeEnum type) {
        dispatcher.onApplicationEvent(new DataChangedEvent(ConfigGroupEnum.RULE, type, List.of(rule)));
    }

    private static RuleData rule(final String id, final String namespace, final String name) {
        RuleData rule = new RuleData();
        rule.setId(id);
        rule.setNamespaceId(namespace);
        rule.setName(name);
        return rule;
    }

    private static final class TestListener extends HttpLongPollingDataChangedListener {

        private final AtomicInteger serializations = new AtomicInteger();

        private final List<DataEventTypeEnum> callbacks = Collections.synchronizedList(new ArrayList<>());

        private TestListener(final HttpSyncProperties properties) {
            super(properties);
        }

        @Override
        protected void updateCache(final ConfigGroupEnum group, final Supplier<List<?>> load, final String namespaceId) {
            serializations.incrementAndGet();
            super.updateCache(group, load, namespaceId);
        }

        @Override
        protected void afterRuleChanged(final List<RuleData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
            callbacks.add(eventType);
            super.afterRuleChanged(changed, eventType, namespaceId);
        }

        private ConfigDataCache cached(final String namespaceId) {
            return CACHE.get(buildCacheKey(namespaceId, ConfigGroupEnum.RULE.name()));
        }

        private ConfigDataCache cacheOf(final ConfigGroupEnum group, final String namespaceId) {
            return CACHE.get(buildCacheKey(namespaceId, group.name()));
        }

        private void seedCache(final ConfigGroupEnum group, final String namespaceId) {
            String key = buildCacheKey(namespaceId, group.name());
            CACHE.putIfAbsent(key, new ConfigDataCache(key, "[]", "seed", 0, namespaceId));
        }

        private void clearCache() {
            CACHE.clear();
        }
    }
}
