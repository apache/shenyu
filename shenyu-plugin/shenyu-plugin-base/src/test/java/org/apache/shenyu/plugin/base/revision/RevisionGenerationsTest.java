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

package org.apache.shenyu.plugin.base.revision;

import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.junit.jupiter.api.Test;

import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RevisionGenerationsTest {

    private static final String NAMESPACE = "ns";

    @Test
    void slowPreparationDoesNotBlockAdmissionAndAnOldLeaseSurvivesActivation() throws Exception {
        RevisionGenerations<String> generations = new RevisionGenerations<>(2);
        try (RevisionGenerations.Lease<String> initial = generations.acquire()) {
            assertNull(initial.getView());
        }
        generations.apply(NAMESPACE, revision(1), unused -> "first");
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch finish = new CountDownLatch(1);
        CompletableFuture<Void> reload = CompletableFuture.runAsync(() -> generations.apply(NAMESPACE, revision(2), previous -> {
            assertEquals("first", previous);
            started.countDown();
            await(finish);
            return "second";
        }));
        try {
            await(started);
            try (RevisionGenerations.Lease<String> old = CompletableFuture.supplyAsync(generations::acquire).get(5, TimeUnit.SECONDS)) {
                assertEquals("first", old.getView());
                finish.countDown();
                reload.get(5, TimeUnit.SECONDS);
                assertEquals("first", old.getView());
                assertActiveView(generations, "second");
            }
        } finally {
            finish.countDown();
        }
    }

    @Test
    void failedPreparationAndDuplicateReleaseDoNotEvictAnActiveView() {
        RevisionGenerations<String> generations = new RevisionGenerations<>(1);
        generations.apply(NAMESPACE, revision(1), unused -> "first");
        RevisionGenerations.Lease<String> lease = generations.acquire();
        assertThrows(IllegalStateException.class, () -> generations.apply(NAMESPACE, revision(2), previous -> "cannot yet retire"));
        lease.close();
        lease.close();
        assertThrows(IllegalArgumentException.class, () -> generations.apply(NAMESPACE, revision(2), previous -> {
            throw new IllegalArgumentException("incomplete");
        }));
        try (RevisionGenerations.Lease<String> unchanged = generations.acquire()) {
            assertEquals("first", unchanged.getView());
        }
        generations.apply(NAMESPACE, revision(2), previous -> "second");
        assertActiveView(generations, "second");
    }

    private static void assertActiveView(final RevisionGenerations<String> generations, final String expected) {
        try (RevisionGenerations.Lease<String> current = generations.acquire()) {
            assertEquals(expected, current.getView());
        }
    }

    private static void await(final CountDownLatch latch) {
        try {
            assertTrue(latch.await(5, TimeUnit.SECONDS));
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new AssertionError(ex);
        }
    }

    private static NamespaceConfigRevision revision(final long number) {
        String payload = "full-state-" + number;
        return new NamespaceConfigRevision(NAMESPACE, number, number - 1, DigestUtils.sha256Hex(payload), payload);
    }
}
