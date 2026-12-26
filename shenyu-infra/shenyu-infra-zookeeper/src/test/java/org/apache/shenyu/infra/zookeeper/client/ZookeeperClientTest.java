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

package org.apache.shenyu.infra.zookeeper.client;

import org.apache.curator.framework.CuratorFramework;
import org.apache.curator.test.TestingServer;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.infra.zookeeper.config.ZookeeperConfig;
import org.apache.zookeeper.CreateMode;
import org.apache.zookeeper.KeeperException;
import org.apache.zookeeper.ZooDefs;
import org.apache.zookeeper.data.ACL;
import org.apache.zookeeper.data.Id;
import org.apache.zookeeper.server.auth.DigestAuthenticationProvider;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.AdditionalAnswers.delegatesTo;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;

/**
 * Test cases for ZookeeperClient.
 */
class ZookeeperClientTest {

    private static TestingServer testingServer;

    private static ZookeeperClient client;

    @BeforeAll
    static void setUp() throws Exception {
        testingServer = new TestingServer(2181, true);
        ZookeeperConfig config = ZookeeperConfig.builder()
                .url("127.0.0.1:2181")
                .namespace("test")
                .baseSleepTimeMilliseconds(1000)
                .maxRetries(3)
                .sessionTimeoutMilliseconds(60000)
                .connectionTimeoutMilliseconds(15000)
                .maxSleepTimeMilliseconds(1000)
                .build();
        client = ZookeeperClient.builder().config(config).build();
        client.start();
    }

    @AfterAll
    static void tearDown() throws Exception {
        if (Objects.nonNull(client)) {
            client.close();
        }
        if (Objects.nonNull(testingServer)) {
            testingServer.close();
        }
    }

    @Test
    void testCreateAndGet() {
        String key = "/test/key1";
        String value = "value1";
        client.createOrUpdate(key, value, CreateMode.PERSISTENT);
        assertTrue(client.isExist(key));
        assertEquals(value, client.get(key));
    }

    @Test
    void testUpdate() {
        String key = "/test/key2";
        String value1 = "value1";
        String value2 = "value2";
        client.createOrUpdate(key, value1, CreateMode.PERSISTENT);
        assertEquals(value1, client.get(key));
        client.createOrUpdate(key, value2, CreateMode.PERSISTENT);
        assertEquals(value2, client.get(key));
    }

    @Test
    void testDelete() {
        String key = "/test/key3";
        String value = "value3";
        client.createOrUpdate(key, value, CreateMode.PERSISTENT);
        assertTrue(client.isExist(key));
        client.delete(key);
        assertFalse(client.isExist(key));
    }

    @Test
    void testGetChildren() {
        String parent = "/test/parent";
        client.createOrUpdate(parent + "/child1", "value1", CreateMode.PERSISTENT);
        client.createOrUpdate(parent + "/child2", "value2", CreateMode.PERSISTENT);
        List<String> children = client.getChildren(parent);
        assertNotNull(children);
        assertEquals(2, children.size());
        assertTrue(children.contains("child1"));
        assertTrue(children.contains("child2"));
    }

    @Test
    void testDeleteKeepingChildrenOfNodeWithoutChildren() {
        String key = "/test/leaf";
        client.createOrUpdate(key, "value", CreateMode.PERSISTENT);

        client.deleteKeepingChildren(key);

        assertFalse(client.isExist(key));
    }

    @Test
    void testDeleteKeepingChildrenOfNodeWithChildren() {
        String key = "/test/order";
        client.createOrUpdate(key, "order", CreateMode.PERSISTENT);
        client.createOrUpdate(key + "/findById", "findById", CreateMode.PERSISTENT);
        client.createOrUpdate(key + "/findById/v2", "v2", CreateMode.PERSISTENT);
        client.createOrUpdate(key + "/save", "save", CreateMode.PERSISTENT);

        client.deleteKeepingChildren(key);

        assertEquals("", client.getDirectly(key));
        assertEquals("findById", client.getDirectly(key + "/findById"));
        assertEquals("v2", client.getDirectly(key + "/findById/v2"));
        assertEquals("save", client.getDirectly(key + "/save"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsAConcurrentChange() throws Exception {
        String key = createOrder("/test/changed");

        deleteDuring(key, 1, curator -> curator.setData().forPath(key + "/findById", "new".getBytes(StandardCharsets.UTF_8)));

        assertEquals("", client.getDirectly(key));
        assertEquals("new", client.getDirectly(key + "/findById"));
        assertEquals("save", client.getDirectly(key + "/save"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsAConcurrentlyReplacedChild() throws Exception {
        String key = createOrder("/test/replaced");

        deleteDuring(key, 1, curator -> replace(curator, key + "/findById", "new"));

        assertEquals("", client.getDirectly(key));
        assertEquals("new", client.getDirectly(key + "/findById"));
        assertEquals("save", client.getDirectly(key + "/save"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsAConcurrentlyReplacedNestedChild() throws Exception {
        String key = createOrder("/test/replacedNested");
        client.createOrUpdate(key + "/findById/v2", "v2", CreateMode.PERSISTENT);

        deleteDuring(key, 1, curator -> replace(curator, key + "/findById/v2", "new"));

        assertEquals("", client.getDirectly(key));
        assertEquals("findById", client.getDirectly(key + "/findById"));
        assertEquals("new", client.getDirectly(key + "/findById/v2"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsTheChildOfAConcurrentlyReplacedNode() throws Exception {
        String key = createOrder("/test/replacedParent");

        deleteDuring(key, 1, curator -> {
            replace(curator, key, "order");
            curator.create().forPath(key + "/findById", "new".getBytes(StandardCharsets.UTF_8));
            curator.create().forPath(key + "/save", "new".getBytes(StandardCharsets.UTF_8));
        });

        assertEquals("", client.getDirectly(key));
        assertEquals("new", client.getDirectly(key + "/findById"));
        assertEquals("new", client.getDirectly(key + "/save"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsAConcurrentlyAddedChild() throws Exception {
        String key = createOrder("/test/added");

        deleteDuring(key, 1, curator -> curator.create().forPath(key + "/update", "update".getBytes(StandardCharsets.UTF_8)));

        assertEquals("", client.getDirectly(key));
        assertEquals("findById", client.getDirectly(key + "/findById"));
        assertEquals("update", client.getDirectly(key + "/update"));
    }

    @Test
    void testDeleteKeepingChildrenDoesNotRestoreAConcurrentlyRemovedChild() throws Exception {
        String key = createOrder("/test/removed");

        deleteDuring(key, 1, curator -> curator.delete().forPath(key + "/save"));

        assertEquals("", client.getDirectly(key));
        assertEquals(List.of("findById"), client.getChildren(key));
    }

    @Test
    void testDeleteKeepingChildrenGivesUpWhenTheChildrenKeepChanging() throws Exception {
        String key = createOrder("/test/changing");

        ShenyuException exception = assertThrows(ShenyuException.class, () ->
                deleteDuring(key, Integer.MAX_VALUE, curator -> curator.setData().forPath(key + "/findById", "new".getBytes(StandardCharsets.UTF_8))));

        assertInstanceOf(KeeperException.BadVersionException.class, exception.getCause());
        assertEquals("order", client.getDirectly(key));
        assertEquals("new", client.getDirectly(key + "/findById"));
    }

    @Test
    void testDeleteKeepingChildrenKeepsTheAcl() throws Exception {
        String key = createOrder("/test/acl");
        List<ACL> parentAcl = List.of(new ACL(ZooDefs.Perms.ALL, new Id("ip", "127.0.0.1")));
        List<ACL> childAcl = List.of(new ACL(ZooDefs.Perms.ALL, new Id("ip", "127.0.0.1")), new ACL(ZooDefs.Perms.READ, ZooDefs.Ids.ANYONE_ID_UNSAFE));
        curator().setACL().withACL(parentAcl).forPath(key);
        curator().setACL().withACL(childAcl).forPath(key + "/findById");

        client.deleteKeepingChildren(key);

        assertEquals("", client.getDirectly(key));
        assertEquals(parentAcl, curator().getACL().forPath(key));
        assertEquals(childAcl, curator().getACL().forPath(key + "/findById"));
        assertEquals(ZooDefs.Ids.OPEN_ACL_UNSAFE, curator().getACL().forPath(key + "/save"));
    }

    @Test
    void testDeleteKeepingChildrenDoesNotWriteBackAMaskedAcl() throws Exception {
        String key = createOrder("/test/masked");
        // without the ADMIN permission this client reads the digest as 'operator:x'
        curator().setACL().withACL(List.of(
                new ACL(ZooDefs.Perms.ALL & ~ZooDefs.Perms.ADMIN, ZooDefs.Ids.ANYONE_ID_UNSAFE),
                new ACL(ZooDefs.Perms.ALL, new Id("digest", DigestAuthenticationProvider.generateDigest("operator:secret"))))).forPath(key + "/findById");

        assertThrows(ShenyuException.class, () -> client.deleteKeepingChildren(key));

        assertEquals("order", client.getDirectly(key));
        assertEquals("findById", client.getDirectly(key + "/findById"));
    }

    @Test
    void testDeleteKeepingChildrenDoesNotTurnAnEphemeralNodeIntoAPersistentOne() throws Exception {
        String key = createOrder("/test/ephemeral");
        client.createOrUpdate(key + "/instance", "instance", CreateMode.EPHEMERAL);

        assertThrows(ShenyuException.class, () -> client.deleteKeepingChildren(key));

        assertEquals("order", client.getDirectly(key));
        assertTrue(curator().checkExists().forPath(key + "/instance").getEphemeralOwner() != 0);
    }

    private static String createOrder(final String key) {
        client.createOrUpdate(key, "order", CreateMode.PERSISTENT);
        client.createOrUpdate(key + "/findById", "findById", CreateMode.PERSISTENT);
        client.createOrUpdate(key + "/save", "save", CreateMode.PERSISTENT);
        return key;
    }

    private static void replace(final CuratorFramework curator, final String path, final String data) throws Exception {
        curator.delete().deletingChildrenIfNeeded().forPath(path);
        curator.create().forPath(path, data.getBytes(StandardCharsets.UTF_8));
    }

    /**
     * Delete the key while another process makes a change after the children were read, in the first attempts.
     */
    private static void deleteDuring(final String key, final int attempts, final Change change) throws Exception {
        CuratorFramework curator = curator();
        CuratorFramework intercepted = mock(CuratorFramework.class, delegatesTo(curator));
        AtomicInteger transactions = new AtomicInteger();
        // the children were read before the transaction is started
        doAnswer(invocation -> {
            if (transactions.incrementAndGet() <= attempts) {
                change.apply(curator);
            }
            return curator.transaction();
        }).when(intercepted).transaction();
        curatorField().set(client, intercepted);
        try {
            client.deleteKeepingChildren(key);
        } finally {
            curatorField().set(client, curator);
        }
    }

    private static CuratorFramework curator() throws ReflectiveOperationException {
        return (CuratorFramework) curatorField().get(client);
    }

    private static Field curatorField() throws NoSuchFieldException {
        Field field = ZookeeperClient.class.getDeclaredField("client");
        field.setAccessible(true);
        return field;
    }

    @FunctionalInterface
    private interface Change {

        void apply(CuratorFramework curator) throws Exception;
    }
}
