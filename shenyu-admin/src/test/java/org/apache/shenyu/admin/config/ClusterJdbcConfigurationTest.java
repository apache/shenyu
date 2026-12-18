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

package org.apache.shenyu.admin.config;

import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.junit.jupiter.api.Test;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.core.io.ClassPathResource;
import org.springframework.integration.jdbc.lock.DefaultLockRepository;
import org.springframework.integration.jdbc.lock.JdbcLockRegistry;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.datasource.DataSourceTransactionManager;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.springframework.jdbc.datasource.init.ResourceDatabasePopulator;

import java.util.UUID;
import java.util.concurrent.locks.Lock;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ClusterJdbcConfigurationTest {

    @Test
    void usesConfiguredSecondsForAcquisitionAndRenewal() {
        DriverManagerDataSource dataSource = new DriverManagerDataSource(
                "jdbc:h2:mem:lock-" + UUID.randomUUID() + ";DB_CLOSE_DELAY=-1;MODE=MySQL", "sa", "");
        JdbcTemplate jdbc = new JdbcTemplate(dataSource);
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            new ResourceDatabasePopulator(new ClassPathResource("sql-script/h2/schema.sql")).execute(dataSource);
            ClusterJdbcConfiguration config = new ClusterJdbcConfiguration();
            ClusterProperties properties = new ClusterProperties();
            properties.setLockTtl(37L);
            DefaultLockRepository repository = config.defaultLockRepository(dataSource);
            context.registerBean(DataSourceTransactionManager.class, () -> new DataSourceTransactionManager(dataSource));
            context.registerBean(DefaultLockRepository.class, () -> repository);
            context.refresh();

            JdbcLockRegistry registry = config.jdbcLockRegistry(repository, properties);
            Lock lock = registry.obtain("test");
            assertTrue(lock.tryLock());
            try {
                String lifetime = "SELECT DATEDIFF('SECOND', CREATED_DATE, EXPIRED_AFTER) FROM SHENYU_LOCK";
                assertEquals(37L, jdbc.queryForObject(lifetime, Long.class));
                jdbc.update("UPDATE SHENYU_LOCK SET EXPIRED_AFTER = CREATED_DATE");
                registry.renewLock("test");
                assertTrue(jdbc.queryForObject(lifetime, Long.class) >= 37L);
            } finally {
                lock.unlock();
            }
            assertEquals(0, jdbc.queryForObject("SELECT COUNT(*) FROM SHENYU_LOCK", Integer.class));
        } finally {
            jdbc.execute("SHUTDOWN");
        }
    }
}
