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

package org.apache.shenyu.admin.spring;

import org.apache.ibatis.io.Resources;
import org.apache.shenyu.admin.config.properties.DataBaseProperties;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.api.parallel.Isolated;
import org.springframework.boot.autoconfigure.jdbc.DataSourceProperties;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.util.ReflectionTestUtils;

import java.nio.charset.Charset;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.Statement;
import java.util.UUID;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;

@Isolated("LocalDataSourceLoader changes the MyBatis resource charset")
class LocalDataSourceLoaderTest {

    private final Charset originalCharset = Resources.getCharset();

    private final DataBaseProperties database = new DataBaseProperties();

    private final DataSourceProperties source = new DataSourceProperties();

    private final LocalDataSourceLoader loader = new LocalDataSourceLoader();

    @AfterEach
    void restoreCharset() {
        Resources.setCharset(originalCharset);
    }

    @Test
    void registersOnlyForH2() {
        ApplicationContextRunner runner = new ApplicationContextRunner()
                .withBean(DataBaseProperties.class, () -> database)
                .withUserConfiguration(LocalDataSourceLoader.class);
        runner.withPropertyValues("shenyu.database.dialect=h2").run(context -> assertThat(context).hasSingleBean(LocalDataSourceLoader.class));
        runner.withPropertyValues("shenyu.database.dialect=mysql").run(context -> assertThat(context).doesNotHaveBean(LocalDataSourceLoader.class));
    }

    @Test
    void skipsDisabledInitializationAndUnrelatedBeans() {
        ReflectionTestUtils.setField(loader, "dataBaseProperties", database);
        database.setInitEnable(false);
        assertThat(loader.postProcessAfterInitialization(source, "source")).isSameAs(source);
        database.setInitEnable(true);
        assertThat(loader.postProcessAfterInitialization(database, "database")).isSameAs(database);
    }

    @Test
    void executesClasspathThenUtf8FileAndClosesInitializationConnection(@TempDir final Path directory) throws Exception {
        Path script = Files.writeString(directory.resolve("seed.sql"), "INSERT INTO loader_test VALUES ('网关');");
        configure("local-loader.sql;file:" + script);
        try (Connection connection = DriverManager.getConnection(source.getUrl()); Statement statement = connection.createStatement()) {
            assertThat(loader.postProcessAfterInitialization(source, "source")).isSameAs(source);
            try (ResultSet result = statement.executeQuery("SELECT label FROM loader_test")) {
                assertThat(result.next()).isTrue();
                assertThat(result.getString(1)).isEqualTo("网关");
                assertThat(result.next()).isFalse();
            }
            assertSingleSession(statement);
        }
    }

    @Test
    void closesConnectionAndReportsMissingScript(@TempDir final Path directory) throws Exception {
        configure("file:" + directory.resolve("missing.sql"));
        try (Connection connection = DriverManager.getConnection(source.getUrl()); Statement statement = connection.createStatement()) {
            ShenyuException error = assertThrows(ShenyuException.class, () -> loader.postProcessAfterInitialization(source, "source"));
            assertThat(error).hasMessageContaining("missing.sql");
            assertSingleSession(statement);
        }
    }

    private void configure(final String scripts) {
        ReflectionTestUtils.setField(loader, "dataBaseProperties", database);
        database.setInitEnable(true);
        database.setInitScript(scripts);
        source.setUrl("jdbc:h2:mem:" + UUID.randomUUID());
    }

    private void assertSingleSession(final Statement statement) throws Exception {
        try (ResultSet sessions = statement.executeQuery("SELECT COUNT(*) FROM INFORMATION_SCHEMA.SESSIONS")) {
            assertThat(sessions.next()).isTrue();
            assertThat(sessions.getInt(1)).isOne();
        }
    }
}
