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

package org.apache.shenyu.common.concurrent;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.TimeUnit;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for MemoryLimitCalculator.
 */
public class MemoryLimitCalculatorTest {

    @TempDir
    private Path tempDir;

    @Test
    public void testCalculateWhenIllegalPercentage() {
        float largerThanOne = 2;
        float zero = 0;
        float lessThanZero = -1;
        assertThrows(IllegalArgumentException.class, () -> MemoryLimitCalculator.calculate(largerThanOne));
        assertThrows(IllegalArgumentException.class, () -> MemoryLimitCalculator.calculate(zero));
        assertThrows(IllegalArgumentException.class, () -> MemoryLimitCalculator.calculate(lessThanZero));
    }

    @Test
    public void testCalculate() {
        float percentage = 0.5f;
        assertEquals((long) (MemoryLimitCalculator.maxAvailable() * percentage), MemoryLimitCalculator.calculate(percentage));
    }

    @Test
    public void testDefaultCalculate() {
        assertEquals((long) (MemoryLimitCalculator.maxAvailable() * 0.8), MemoryLimitCalculator.defaultLimit());
    }

    @Test
    public void testMaxAvailableCountsMemoryTheHeapCanStillCommit() {
        // The available memory must account for the part of the heap the JVM can
        // still commit up to -Xmx, not only the free part of the committed heap.
        final Runtime runtime = Runtime.getRuntime();
        // GC may shrink the committed heap before the calculator refreshes its cached sample.
        await().atMost(5, TimeUnit.SECONDS).untilAsserted(() -> {
            final long available = MemoryLimitCalculator.maxAvailable();
            final long uncommitted = runtime.maxMemory() - runtime.totalMemory();
            assertTrue(available >= uncommitted, () -> "Available bytes " + available + " < uncommitted bytes " + uncommitted);
        });
    }

    @Test
    public void testShutdownAfterRefreshStarted() throws Exception {
        verifyShutdown("warm");
    }

    @Test
    public void testFirstAccessDuringShutdown() throws Exception {
        verifyShutdown("cold");
    }

    private void verifyShutdown(final String mode) throws Exception {
        Path success = tempDir.resolve("success");
        String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
        Process process = new ProcessBuilder(java, "-cp", System.getProperty("java.class.path"),
                ShutdownProbe.class.getName(), mode, success.toString()).redirectErrorStream(true).start();
        try {
            assertTrue(process.waitFor(15, TimeUnit.SECONDS), "Shutdown probe timed out");
            String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            assertEquals(0, process.exitValue(), output);
            // Exceptions in a shutdown hook do not change the exit code.
            assertTrue(Files.exists(success), output);
        } finally {
            process.destroyForcibly();
        }
    }

    /**
     * Exercises real JVM shutdown without shutting down the test runner.
     */
    public static final class ShutdownProbe {

        private ShutdownProbe() {
        }

        /**
         * Read memory after the original refresh worker has stopped, or for the first time during shutdown.
         *
         * @param args warm or cold start and the success marker path
         */
        public static void main(final String[] args) {
            boolean warm = "warm".equals(args[0]);
            if (warm) {
                MemoryLimitCalculator.maxAvailable();
            }
            List<Thread> workers = refreshWorkers();
            assertEquals(warm ? 1 : 0, workers.size());
            Runtime.getRuntime().addShutdownHook(new Thread(() -> verifyLateRead(workers, Path.of(args[1]))));
            System.exit(0);
        }

        private static void verifyLateRead(final List<Thread> workers, final Path success) {
            // Shutdown hooks run concurrently. Wait for the calculator's hook to stop its worker.
            for (Thread worker : workers) {
                try {
                    worker.join(TimeUnit.SECONDS.toMillis(5));
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                    throw new AssertionError(ex);
                }
                assertFalse(worker.isAlive());
            }
            assertTrue(MemoryLimitCalculator.maxAvailable() > 0);
            assertTrue(MemoryLimitCalculator.defaultLimit() > 0);
            assertTrue(refreshWorkers().isEmpty());
            try {
                Files.createFile(success);
            } catch (IOException ex) {
                throw new AssertionError(ex);
            }
        }

        private static List<Thread> refreshWorkers() {
            return Thread.getAllStackTraces().keySet().stream()
                    .filter(thread -> thread.getName().contains("Shenyu-Memory-Calculator-"))
                    .toList();
        }
    }
}
