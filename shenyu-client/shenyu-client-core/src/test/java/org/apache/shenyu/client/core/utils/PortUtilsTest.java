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

package org.apache.shenyu.client.core.utils;

import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.BoundServerPort;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.support.DefaultListableBeanFactory;
import org.springframework.beans.factory.support.GenericBeanDefinition;
import org.springframework.boot.web.embedded.tomcat.TomcatReactiveWebServerFactory;
import org.springframework.boot.web.embedded.tomcat.TomcatServletWebServerFactory;
import org.springframework.boot.web.reactive.context.ReactiveWebServerApplicationContext;
import org.springframework.boot.web.servlet.context.ServletWebServerApplicationContext;
import org.springframework.context.ApplicationContext;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.http.server.reactive.HttpHandler;
import reactor.core.publisher.Mono;

import java.net.BindException;
import java.net.ServerSocket;
import java.util.Objects;

/**
 * Test for {@link PortUtils}.
 */
public class PortUtilsTest {

    @Test
    public void testFindPort() {
        DefaultListableBeanFactory beanFactory = new DefaultListableBeanFactory();
        GenericBeanDefinition beanDefinition = new GenericBeanDefinition();
        beanDefinition.setBeanClass(TomcatServletWebServerFactory.class);
        beanFactory.registerBeanDefinition("webServerFactory", beanDefinition);

        int port = PortUtils.findPort(beanFactory);
        Assertions.assertEquals(8080, port);
    }

    @Test
    public void testFindPortReportsActuallyBoundPort() {
        // issue #8426: with server.port=0 the configured value stays 0 while the
        //embedded server binds a random port; discovery must report the bound one
        final ServletWebServerApplicationContext context = new ServletWebServerApplicationContext();
        final TomcatServletWebServerFactory factory = new TomcatServletWebServerFactory(0);
        context.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class, () -> factory);
        try {
            context.refresh();
            final int bound = context.getWebServer().getPort();
            final int detected = PortUtils.findPort(context);
            Assertions.assertTrue(bound > 0);
            Assertions.assertEquals(bound, detected);
        } finally {
            context.close();
        }
    }

    @Test
    public void testFindPortReturnsConfiguredPortOfRunningServer() {
        // The candidate port is released before the server binds it, so another
        // process can take it in between. Retry with a fresh candidate instead
        // of failing on a shared CI machine.
        for (int attempt = 0; attempt < 5; attempt++) {
            final int candidate = availablePort();
            final ServletWebServerApplicationContext context = new ServletWebServerApplicationContext();
            final TomcatServletWebServerFactory factory = new TomcatServletWebServerFactory(candidate);
            context.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class, () -> factory);
            try {
                context.refresh();
                Assertions.assertEquals(candidate, PortUtils.findPort(context));
                return;
            } catch (final RuntimeException raced) {
                if (!causedByBindFailure(raced)) {
                    throw raced;
                }
            } finally {
                context.close();
            }
        }
        Assertions.fail("no candidate port could be bound by the embedded server");
    }

    @Test
    public void testFindPortBeanFactoryNeverReportsConfiguredZero() {
        // The factory reflective variant answers with the configured port, which
        // is 0 for a random port, so it must never report 0 as the port
        final DefaultListableBeanFactory beanFactory = new DefaultListableBeanFactory();
        final GenericBeanDefinition beanDefinition = new GenericBeanDefinition();
        beanDefinition.setBeanClass(TomcatServletWebServerFactory.class);
        beanDefinition.getPropertyValues().add("port", 0);
        beanFactory.registerBeanDefinition("webServerFactory", beanDefinition);
        try {
            final int port = PortUtils.findPort(beanFactory);
            Assertions.assertTrue(port > 0, "a configured 0 must never be reported as a port: " + port);
        } catch (final ShenyuException expected) {
            Assertions.assertTrue(expected.getMessage().contains("advertised port"), expected.getMessage());
        }
    }

    @Test
    public void testFindPortSkipsManagementServerContext() {
        // A separate management server is not the port the client registers with
        final ServletWebServerApplicationContext root = new ServletWebServerApplicationContext();
        final TomcatServletWebServerFactory rootFactory = new TomcatServletWebServerFactory(0);
        root.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class, () -> rootFactory);
        try {
            root.refresh();
            final int applicationPort = root.getWebServer().getPort();
            final ServletWebServerApplicationContext management = new ServletWebServerApplicationContext();
            management.setServerNamespace(BoundServerPort.MANAGEMENT_NAMESPACE);
            final TomcatServletWebServerFactory managementFactory = new TomcatServletWebServerFactory(0);
            management.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class, () -> managementFactory);
            management.setParent(root);
            try {
                management.refresh();
                final int managementPort = management.getWebServer().getPort();
                Assertions.assertTrue(managementPort > 0);
                Assertions.assertNotEquals(applicationPort, managementPort);
                assertChildResolvesOwningServerPort(management, applicationPort);
            } finally {
                management.close();
            }
        } finally {
            root.close();
        }
    }

    private void assertChildResolvesOwningServerPort(final ApplicationContext parent, final int expectedPort) {
        final AnnotationConfigApplicationContext child = new AnnotationConfigApplicationContext();
        child.setParent(parent);
        try {
            child.refresh();
            Assertions.assertEquals(expectedPort, PortUtils.findPort(child));
        } finally {
            child.close();
        }
    }

    private int availablePort() {
        try (ServerSocket socket = new ServerSocket(0)) {
            return socket.getLocalPort();
        } catch (final Exception unavailable) {
            throw new IllegalStateException("no free port could be reserved", unavailable);
        }
    }

    private boolean causedByBindFailure(final Throwable error) {
        Throwable current = error;
        while (Objects.nonNull(current)) {
            if (current instanceof BindException) {
                return true;
            }
            current = current.getCause();
        }
        return false;
    }

    @Test
    public void testFindPortWalksToOwningServerContext() {
        final ServletWebServerApplicationContext root = new ServletWebServerApplicationContext();
        final TomcatServletWebServerFactory factory = new TomcatServletWebServerFactory(0);
        root.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class, () -> factory);
        try {
            root.refresh();
            final int bound = root.getWebServer().getPort();
            Assertions.assertTrue(bound > 0);
            assertChildResolvesOwningServerPort(root, bound);
        } finally {
            root.close();
        }
    }

    @Test
    public void testFindPortFromRunningReactiveServer() {
        final ReactiveWebServerApplicationContext context = new ReactiveWebServerApplicationContext();
        final TomcatReactiveWebServerFactory factory = new TomcatReactiveWebServerFactory(0);
        context.registerBean("reactiveWebServerFactory", TomcatReactiveWebServerFactory.class, () -> factory);
        context.registerBean("httpHandler", HttpHandler.class, () -> (request, response) -> Mono.empty());
        try {
            context.refresh();
            final int bound = context.getWebServer().getPort();
            final int detected = PortUtils.findPort(context);
            Assertions.assertTrue(bound > 0);
            Assertions.assertEquals(bound, detected);
        } finally {
            context.close();
        }
    }

    @Test
    public void testFindPortFailsLoudlyInsteadOfRegisteringZero() {
        //a factory configured for a random port but no running owned server
        //(context is not a web-server context): discovery must not silently
        //resolve the non-positive configured value (issue #8426 acceptance)
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            context.registerBean("servletWebServerFactory", TomcatServletWebServerFactory.class,
                    () -> new TomcatServletWebServerFactory(0));
            context.refresh();
            Assertions.assertThrows(ShenyuException.class, () -> PortUtils.findPort(context));
        }
    }

    @Test
    public void testFindPortDiagnosesTotalDiscoveryFailure() {
        //no embedded server, no factory bean, no external connector: the
        //failure must carry the advertised-port diagnostic, not the bare
        //legacy message (issue #8426 "clearly diagnose" acceptance)
        try (AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            context.refresh();
            final ShenyuException e = Assertions.assertThrows(ShenyuException.class,
                    () -> PortUtils.findPort(context));
            Assertions.assertTrue(e.getMessage().contains("advertised port"),
                    "unexpected diagnostic: " + e.getMessage());
            Assertions.assertFalse(e.getMessage().contains("shenyu.client.http.props.port"),
                    "diagnostic must stay client-neutral: " + e.getMessage());
        }
    }

}
