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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.junit.jupiter.api.Test;

import java.time.Duration;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiSelectorCredentialsTest {

    private final SelectorData a = selector("tenant-a");

    private final SelectorData b = selector("tenant-b");

    @Test
    void preparesOnWorkerAndRetiresOnlyTheRotatedVersion() {
        AtomicReference<String> thread = new AtomicReference<>();
        try (AiSelectorCredentials registry = new AiSelectorCredentials(target -> {
            thread.set(Thread.currentThread().getName());
            return secret(target);
        })) {
            AiProxyHandle v1 = handle("v1");
            AiProxyHandle v2 = handle("v2");
            registry.update(a, v1);
            registry.update(b, v1);
            ready(registry, a, v1, "tenant-a-v1");
            ready(registry, b, v1, "tenant-b-v1");
            assertThrows(IllegalStateException.class, () -> registry.acquire(a, v1, "OpenAI", "https://other.example"));
            assertThrows(IllegalStateException.class, () -> registry.acquire(a, v1, "different", v1.getBaseUrl()));
            assertTrue(thread.get().startsWith("shenyu-ai-credential"));
            try (PreparedOutboundCredential.Lease inflight = acquire(registry, a, v1)) {
                registry.update(a, v2);
                ready(registry, a, v2, "tenant-a-v2");
                assertEquals("tenant-a-v1", value(inflight));
                assertThrows(IllegalStateException.class, () -> acquire(registry, a, v1));
                ready(registry, b, v1, "tenant-b-v1");
                registry.removeNamespace("tenant-a");
                assertThrows(IllegalStateException.class, () -> acquire(registry, a, v2));
                assertEquals("tenant-a-v1", value(inflight));
                ready(registry, b, v1, "tenant-b-v1");
            }
        }
    }

    @Test
    void disableAndReenableReprepareOnlyThatNamespace() {
        try (AiSelectorCredentials registry = new AiSelectorCredentials(AiSelectorCredentialsTest::secret)) {
            AiProxyHandle handle = handle("v1");
            registry.update(a, handle);
            registry.update(b, handle);
            ready(registry, a, handle, "tenant-a-v1");
            ready(registry, b, handle, "tenant-b-v1");
            registry.suspendNamespace(a.getNamespaceId());
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, handle));
            AiProxyHandle changed = handle("v2");
            registry.update(a, changed);
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, changed));
            ready(registry, b, handle, "tenant-b-v1");
            registry.resumeNamespace(a.getNamespaceId());
            ready(registry, a, changed, "tenant-a-v2");
            registry.removeNamespace(a.getNamespaceId());
            registry.resumeNamespace(a.getNamespaceId());
            assertNull(registry.handle(a));
        }
    }

    @Test
    void failedRotationRetainsAnAuthorizedVersionButRetargetingNeverBorrowsIt() throws Exception {
        CountDownLatch attempted = new CountDownLatch(1);
        try (AiSelectorCredentials registry = new AiSelectorCredentials(target -> {
            if ("v1".equals(target.version())) {
                return secret(target);
            }
            attempted.countDown();
            throw new IllegalStateException("secret-test-canary");
        })) {
            AiProxyHandle first = handle("v1");
            registry.update(a, first);
            ready(registry, a, first, "tenant-a-v1");
            AiProxyHandle broken = handle("v2");
            registry.update(a, broken);
            assertTrue(attempted.await(5, TimeUnit.SECONDS));
            ready(registry, a, broken, "tenant-a-v1");
            AiProxyHandle otherHost = handle("v2");
            otherHost.setBaseUrl("https://other.example");
            registry.update(a, otherHost);
            IllegalStateException rejected = assertThrows(IllegalStateException.class, () -> acquire(registry, a, otherHost));
            assertFalse(rejected.getMessage().contains("canary"));
            assertNull(rejected.getCause());
        }
    }

    @Test
    void rejectsUnsupportedOrIncompleteConfigBeforeResolution() {
        CountDownLatch invoked = new CountDownLatch(1);
        try (AiSelectorCredentials registry = new AiSelectorCredentials(target -> {
            invoked.countDown();
            return secret(target);
        })) {
            AiProxyHandle unsupported = handle("v1");
            unsupported.setProvider("other-provider");
            registry.update(a, unsupported);
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, unsupported));
            AiProxyHandle missingVersion = handle(null);
            registry.update(a, missingVersion);
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, missingVersion));
            AiProxyHandle dual = handle("v1");
            dual.setProxyEnabled("true");
            registry.update(a, dual);
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, dual));
            assertEquals(1, invoked.getCount());
        }
    }

    @Test
    void missingOrMismatchedSourceBindingDoesNotPublish() throws Exception {
        CountDownLatch attempted = new CountDownLatch(1);
        try (AiSelectorCredentials registry = new AiSelectorCredentials(target -> {
            attempted.countDown();
            OutboundCredentialTarget mismatch = new OutboundCredentialTarget(target.capability(), "other", target.owner(),
                    target.endpoint(), target.reference(), target.version());
            return secret(mismatch);
        })) {
            AiProxyHandle handle = handle("v1");
            registry.update(a, handle);
            assertTrue(attempted.await(5, TimeUnit.SECONDS));
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, handle));
        }
    }

    @Test
    void completedCandidateCannotResurrectRemovedSelector() throws Exception {
        CountDownLatch preparing = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        AtomicReference<PreparedOutboundCredential> candidate = new AtomicReference<>();
        AtomicReference<OutboundCredentialTarget> target = new AtomicReference<>();
        try (AiSelectorCredentials registry = new AiSelectorCredentials(binding -> {
            target.set(binding);
            preparing.countDown();
            while (release.getCount() > 0) {
                try {
                    release.await(5, TimeUnit.SECONDS);
                } catch (InterruptedException ignored) {
                    // Simulate a source which completes even when the scheduler cancels its job.
                }
            }
            PreparedOutboundCredential material = secret(binding);
            candidate.set(material);
            return material;
        })) {
            AiProxyHandle handle = handle("v1");
            registry.update(a, handle);
            assertTrue(preparing.await(5, TimeUnit.SECONDS));
            registry.remove(a);
            release.countDown();
            await().atMost(Duration.ofSeconds(5)).untilAsserted(() -> {
                assertNotNull(candidate.get());
                assertThrows(IllegalStateException.class, () -> candidate.get().acquire(target.get()));
            });
            assertNull(registry.handle(a));
            assertThrows(IllegalStateException.class, () -> acquire(registry, a, handle));
        } finally {
            release.countDown();
        }
    }

    private static PreparedOutboundCredential.Lease acquire(final AiSelectorCredentials registry, final SelectorData selector, final AiProxyHandle handle) {
        return registry.acquire(selector, handle, handle.getProvider(), handle.getBaseUrl());
    }

    private static void ready(final AiSelectorCredentials registry, final SelectorData selector, final AiProxyHandle handle, final String expected) {
        await().atMost(Duration.ofSeconds(5)).untilAsserted(() -> {
            try (PreparedOutboundCredential.Lease lease = acquire(registry, selector, handle)) {
                assertEquals(expected, value(lease));
            } catch (IllegalStateException e) {
                throw new AssertionError("candidate has not been published", e);
            }
        });
    }

    private static String value(final PreparedOutboundCredential.Lease lease) {
        return lease.apply(key -> key);
    }

    private static PreparedOutboundCredential secret(final OutboundCredentialTarget target) {
        return new PreparedOutboundCredential(target, target.namespace() + "-" + target.version());
    }

    private static SelectorData selector(final String namespace) {
        SelectorData selector = new SelectorData();
        selector.setId("shared-selector-id");
        selector.setNamespaceId(namespace);
        return selector;
    }

    private static AiProxyHandle handle(final String version) {
        AiProxyHandle handle = new AiProxyHandle();
        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://primary.example/v1");
        handle.setCredentialRef("orders");
        handle.setCredentialVersion(version);
        return handle;
    }
}
