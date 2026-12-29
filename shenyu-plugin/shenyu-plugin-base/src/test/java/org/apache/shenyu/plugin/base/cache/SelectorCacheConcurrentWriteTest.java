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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.common.dto.SelectorData;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Concurrent configuration writes must not let the index snapshot fall behind the
 * selector list.
 *
 * <p>The selector list and the index built from it are published together, in one
 * write, through {@link SelectorCacheState}. A writer that reads the state, updates
 * the shared list map, and then publishes a state derived from the state it read can
 * publish a stale snapshot: the state it read no longer describes the list map it
 * just updated. Another writer's snapshot is dropped the same way, which leaves that
 * plugin unroutable, because the request path reads the snapshot and finds nothing.</p>
 *
 * <p>The write path must therefore be serialized, so that the state a writer
 * publishes always describes the list it published with it. These tests check that
 * the write path is serialized, and that the published snapshot and the published
 * list agree afterwards.</p>
 */
class SelectorCacheConcurrentWriteTest {

    private static final String PLUGIN = "concurrent-write";

    private static final String OTHER_PLUGIN = "concurrent-write-other";

    private final BaseDataCache cache = BaseDataCache.getInstance();

    @BeforeEach
    void setUp() {
        cache.cleanSelectorData();
    }

    @AfterEach
    void tearDown() {
        cache.cleanSelectorData();
    }

    /**
     * A writer that is inside the write path keeps the other writer out of it.
     *
     * <p>The first writer pauses inside the merge, after it has taken the state. The
     * second writer must not be able to publish while the first one is still inside
     * the write path, because the first writer's state would then describe a list
     * that no longer exists. When the second writer does get in, it must do so after
     * the first writer published, and the published snapshot must then describe the
     * published list.</p>
     */
    @Test
    void aWriterInsideTheWritePathKeepsTheOtherWriterOut() throws Exception {
        cache.cacheSelectData(selector("a", 0));

        final CountDownLatch firstWriterIsInside = new CountDownLatch(1);
        final CountDownLatch firstWriterMayLeave = new CountDownLatch(1);
        final CountDownLatch secondWriterGotIn = new CountDownLatch(1);
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<?> first = executor.submit(() -> cache.cacheSelectData(
                    blockingSelector("b", 1, firstWriterIsInside, firstWriterMayLeave)));
            assertTrue(firstWriterIsInside.await(10, TimeUnit.SECONDS),
                    "the first writer must reach the merge");

            final Future<?> second = executor.submit(() -> {
                cache.cacheSelectData(selector("c", 2));
                secondWriterGotIn.countDown();
            });

            // While the first writer is inside the write path, the second one must not
            // have published yet.
            assertFalse(secondWriterGotIn.await(1, TimeUnit.SECONDS),
                    "a second writer must not publish while another writer is inside the write path");

            firstWriterMayLeave.countDown();
            first.get(10, TimeUnit.SECONDS);
            assertTrue(secondWriterGotIn.await(10, TimeUnit.SECONDS),
                    "the second writer must publish once the first writer left");
            second.get(10, TimeUnit.SECONDS);
        } finally {
            firstWriterMayLeave.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }

        final List<SelectorData> list = cache.obtainSelectorData(PLUGIN);
        final SelectorSnapshot snapshot = cache.obtainSelectorSnapshot(PLUGIN);
        assertNotNull(list, "the list must exist");
        assertNotNull(snapshot, "the snapshot must exist");
        assertEquals(List.of("a", "b", "c"), ids(list),
                "the list must hold every selector the writers published");
        assertEquals(ids(list), ids(snapshot.getSelectors()),
                "the snapshot must carry exactly the selectors the list carries");
    }

    /**
     * The same holds for a writer that publishes for a different plugin.
     *
     * <p>The snapshot map is copied from the state the writer read, so a state that
     * no longer describes the current snapshot map drops every plugin whose snapshot
     * was published after it was read. That plugin becomes unroutable: the request
     * path reads the snapshot and finds nothing.</p>
     */
    @Test
    void aWriterInsideTheWritePathKeepsAnotherPluginsSnapshot() throws Exception {
        cache.cacheSelectData(selector("a", 0));

        final CountDownLatch firstWriterIsInside = new CountDownLatch(1);
        final CountDownLatch firstWriterMayLeave = new CountDownLatch(1);
        final CountDownLatch secondWriterGotIn = new CountDownLatch(1);
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<?> first = executor.submit(() -> cache.cacheSelectData(
                    blockingSelector("b", 1, firstWriterIsInside, firstWriterMayLeave)));
            assertTrue(firstWriterIsInside.await(10, TimeUnit.SECONDS),
                    "the first writer must reach the merge");

            final Future<?> second = executor.submit(() -> {
                cache.cacheSelectData(selectorOf(OTHER_PLUGIN, "x", 0));
                secondWriterGotIn.countDown();
            });

            assertFalse(secondWriterGotIn.await(1, TimeUnit.SECONDS),
                    "a second writer must not publish while another writer is inside the write path");

            firstWriterMayLeave.countDown();
            first.get(10, TimeUnit.SECONDS);
            assertTrue(secondWriterGotIn.await(10, TimeUnit.SECONDS),
                    "the second writer must publish once the first writer left");
            second.get(10, TimeUnit.SECONDS);
        } finally {
            firstWriterMayLeave.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }

        final SelectorSnapshot other = cache.obtainSelectorSnapshot(OTHER_PLUGIN);
        assertNotNull(other, "another plugin's snapshot must not be dropped by a racing writer");
        assertEquals(List.of("x"), ids(other.getSelectors()),
                "the other plugin's snapshot must hold its own selectors");
        assertNotNull(cache.obtainSelectorSnapshot(PLUGIN),
                "this plugin's snapshot must exist");
    }

    /**
     * Concurrent writers to the same plugin must all be reflected: no update may be
     * lost, and the snapshot must carry exactly the selectors the list carries.
     */
    @Test
    void concurrentWritersToOnePluginLoseNoUpdate() throws Exception {
        final int writers = 8;
        final int perWriter = 50;
        final ExecutorService executor = Executors.newFixedThreadPool(writers);
        final CountDownLatch start = new CountDownLatch(1);
        final AtomicReference<Throwable> failure = new AtomicReference<>();
        try {
            final Future<?>[] futures = new Future<?>[writers];
            for (int w = 0; w < writers; w++) {
                final int writer = w;
                futures[w] = executor.submit(() -> {
                    try {
                        start.await();
                        for (int i = 0; i < perWriter; i++) {
                            cache.cacheSelectData(selector(writer + "-" + i, i));
                        }
                    } catch (Throwable t) {
                        failure.compareAndSet(null, t);
                    }
                });
            }
            start.countDown();
            for (Future<?> future : futures) {
                future.get(30, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }
        assertNull(failure.get(), "no writer may fail");

        final List<SelectorData> list = cache.obtainSelectorData(PLUGIN);
        final SelectorSnapshot snapshot = cache.obtainSelectorSnapshot(PLUGIN);
        assertNotNull(list, "the list must hold the selectors");
        assertNotNull(snapshot, "the snapshot must exist");
        assertEquals(writers * perWriter, list.size(),
                "the list must hold every selector the writers published");
        assertEquals(ids(list), ids(snapshot.getSelectors()),
                "the snapshot must carry exactly the selectors the list carries");
    }

    /**
     * Concurrent writers to different plugins must not drop each other's snapshot.
     */
    @Test
    void concurrentWritersToDifferentPluginsLoseNoSnapshot() throws Exception {
        final int writers = 8;
        final ExecutorService executor = Executors.newFixedThreadPool(writers);
        final CountDownLatch start = new CountDownLatch(1);
        final AtomicReference<Throwable> failure = new AtomicReference<>();
        try {
            final Future<?>[] futures = new Future<?>[writers];
            for (int w = 0; w < writers; w++) {
                final String plugin = PLUGIN + "-" + w;
                final int writer = w;
                futures[w] = executor.submit(() -> {
                    try {
                        start.await();
                        for (int i = 0; i < 20; i++) {
                            cache.cacheSelectData(selectorOf(plugin, writer + "-" + i, i));
                        }
                    } catch (Throwable t) {
                        failure.compareAndSet(null, t);
                    }
                });
            }
            start.countDown();
            for (Future<?> future : futures) {
                future.get(30, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }
        assertNull(failure.get(), "no writer may fail");

        for (int w = 0; w < writers; w++) {
            final String plugin = PLUGIN + "-" + w;
            final List<SelectorData> list = cache.obtainSelectorData(plugin);
            final SelectorSnapshot snapshot = cache.obtainSelectorSnapshot(plugin);
            assertNotNull(list, "the list of " + plugin + " must exist");
            assertNotNull(snapshot, "the snapshot of " + plugin + " must not be dropped by a racing writer");
            assertEquals(ids(list), ids(snapshot.getSelectors()),
                    "the snapshot of " + plugin + " must carry exactly the selectors its list carries");
        }
    }

    private static List<String> ids(final List<SelectorData> selectors) {
        return selectors.stream().map(SelectorData::getId).sorted().toList();
    }

    private static SelectorData selector(final String id, final int sort) {
        return selectorOf(PLUGIN, id, sort);
    }

    private static SelectorData selectorOf(final String pluginName, final String id, final int sort) {
        return SelectorData.builder()
                .id(id)
                .pluginName(pluginName)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(1)
                .matchMode(0)
                .sort(sort)
                .continued(true)
                .build();
    }

    /**
     * A selector whose id is read through a latch.
     *
     * <p>The write path reads the id of every selector it merges, which is where the
     * merge happens. Pausing there places the writer inside the write path, after it
     * has taken the state, which is the point at which a second writer's publish
     * would be rolled back.</p>
     *
     * @param id the selector id
     * @param sort the sort value
     * @param inside counted down when the id is read
     * @param proceed counted down to let the merge proceed
     * @return the selector
     */
    private static SelectorData blockingSelector(final String id, final int sort,
                                                 final CountDownLatch inside, final CountDownLatch proceed) {
        return new BlockingSelectorData(id, sort, inside, proceed);
    }

    /**
     * A selector whose id is read through a latch.
     *
     * <p>The write path reads the id of every selector it merges, which is where the
     * merge happens. Pausing there places the writer inside the write path, after it
     * has taken the state, which is the point at which a second writer's publish
     * would be rolled back.</p>
     */
    private static final class BlockingSelectorData extends SelectorData {

        private final String id;

        private final int sort;

        private final CountDownLatch inside;

        private final CountDownLatch proceed;

        private BlockingSelectorData(final String id, final int sort,
                                     final CountDownLatch inside, final CountDownLatch proceed) {
            this.id = id;
            this.sort = sort;
            this.inside = inside;
            this.proceed = proceed;
            setPluginName(PLUGIN);
            setEnabled(true);
            setLogged(false);
            setMatchRestful(false);
            setType(1);
            setMatchMode(0);
            setContinued(true);
        }

        @Override
        public String getId() {
            inside.countDown();
            try {
                proceed.await(10, TimeUnit.SECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                throw new IllegalStateException(e);
            }
            return id;
        }

        @Override
        public Integer getSort() {
            return sort;
        }
    }
}
