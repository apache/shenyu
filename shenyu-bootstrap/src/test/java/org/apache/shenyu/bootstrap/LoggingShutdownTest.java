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

package org.apache.shenyu.bootstrap;

import ch.qos.logback.classic.LoggerContext;
import ch.qos.logback.classic.joran.JoranConfigurator;
import ch.qos.logback.core.CoreConstants;
import ch.qos.logback.core.joran.spi.JoranException;
import ch.qos.logback.core.status.Status;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test that the logging configurations leave the shutdown to Spring Boot, which stops logging after the application.
 * This reads the configurations only. It does not start or stop an application, so it does not cover that order.
 */
class LoggingShutdownTest {

    @TempDir
    private Path logHome;

    // the logback.xml files of Admin, shenyu-bootstrap and their distributions, a new one belongs here too
    @ParameterizedTest
    @ValueSource(strings = {
        "shenyu-admin/src/main/resources",
        "shenyu-bootstrap/src/main/resources",
        "shenyu-dist/shenyu-admin-dist/docker",
        "shenyu-dist/shenyu-admin-dist/src/main/resources",
        "shenyu-dist/shenyu-bootstrap-dist/docker",
        "shenyu-dist/shenyu-bootstrap-dist/src/main/resources"
    })
    void testLogbackDoesNotStopItselfDuringTheShutdown(final String directory) throws JoranException {
        Path fromModule = Path.of("..", directory, "logback.xml");
        // Maven runs the test in the module, an IDE may run it in the root of the repository
        Path file = Files.isRegularFile(fromModule) ? fromModule : Path.of(directory, "logback.xml");
        assertTrue(Files.isRegularFile(file), () -> "No logging configuration at " + file.toAbsolutePath().normalize());
        LoggerContext context = new LoggerContext();
        context.putProperty("log.home", logHome.toString());
        JoranConfigurator configurator = new JoranConfigurator();
        configurator.setContext(context);
        try {
            configurator.doConfigure(file.toFile());

            // Logback reports most mistakes in a configuration as a status only and goes on with the rest of the file
            List<Status> errors = context.getStatusManager().getCopyOfStatusList().stream()
                    .filter(status -> status.getEffectiveLevel() == Status.ERROR)
                    .collect(Collectors.toList());
            assertEquals(List.of(), errors);
            assertNotNull(context.getLogger("ROOT").iteratorForAppenders().next());
            assertNull(context.getObject(CoreConstants.SHUTDOWN_HOOK_THREAD));
        } finally {
            context.stop();
        }
    }
}
