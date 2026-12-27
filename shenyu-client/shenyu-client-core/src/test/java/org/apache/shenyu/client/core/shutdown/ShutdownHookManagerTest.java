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

package org.apache.shenyu.client.core.shutdown;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.Isolated;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

@Isolated
class ShutdownHookManagerTest {

    private final ShutdownHookManager manager = ShutdownHookManager.get();

    @SuppressWarnings("unchecked")
    private final Set<Object> hooks = (Set<Object>) ReflectionTestUtils.getField(manager, "hooks");

    private final Set<Object> originalHooks = new HashSet<>(hooks);

    @AfterEach
    void restoreHooks() {
        manager.clearShutdownHooks();
        hooks.addAll(originalHooks);
    }

    @Test
    void ordersDistinctRegistrationsByDescendingPriority() {
        manager.clearShutdownHooks();
        Runnable first = mock(Runnable.class);
        Runnable second = mock(Runnable.class);
        Runnable last = mock(Runnable.class);
        manager.addShutdownHook(last, -1);
        manager.addShutdownHook(second, 2);
        manager.addShutdownHook(first);
        manager.addShutdownHook(first, 0);
        manager.addShutdownHook(first, 5);

        assertEquals(List.of(first, second, first, last), manager.getShutdownHooksInOrder());
        assertTrue(manager.hasShutdownHook(first));
        assertTrue(manager.removeShutdownHook(first));
        assertFalse(manager.hasShutdownHook(first));
        assertFalse(manager.removeShutdownHook(first));
        assertEquals(List.of(first, second, last), manager.getShutdownHooksInOrder());
    }

    @Test
    void rejectsNullHooks() {
        assertThrows(IllegalArgumentException.class, () -> manager.addShutdownHook(null));
        assertThrows(IllegalArgumentException.class, () -> manager.addShutdownHook(null, 1));
    }

    @Test
    void rejectsChangesOnceShutdownStarts() {
        Runnable hook = mock(Runnable.class);
        manager.addShutdownHook(hook);
        AtomicBoolean shutdown = (AtomicBoolean) ReflectionTestUtils.getField(manager, "shutdownInProgress");
        boolean previous = shutdown.getAndSet(true);
        try {
            assertTrue(manager.isShutdownInProgress());
            assertThrows(IllegalStateException.class, () -> manager.addShutdownHook(hook));
            assertThrows(IllegalStateException.class, () -> manager.addShutdownHook(hook, 1));
            assertThrows(IllegalStateException.class, () -> manager.removeShutdownHook(hook));
            assertTrue(manager.hasShutdownHook(hook));
        } finally {
            shutdown.set(previous);
        }
    }
}
