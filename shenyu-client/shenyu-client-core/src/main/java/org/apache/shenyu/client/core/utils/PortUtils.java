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

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.BoundServerPort;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.BeanFactory;
import org.springframework.context.ApplicationContext;

import javax.management.MBeanServer;
import javax.management.ObjectName;
import java.lang.management.ManagementFactory;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.Objects;
import java.util.Set;

/**
 * get the port number exposed by the current tomcat.
 */
public class PortUtils {

    private static final Logger LOG = LoggerFactory.getLogger(PortUtils.class);

    /**
     * Guard against malformed context parent chains when walking up to the
     * application context that owns the running web server.
     */
    private static final int MAX_CONTEXT_DEPTH = 8;

    /**
     * Short, actionable diagnostic for a failed port discovery.
     */
    private static final String PORT_NOT_FOUND_MESSAGE =
            "can not find port automatically, please configure the advertised port in the client configuration";

    /**
     * Referenced reflectively so this module keeps no compile-time spring-boot dependency.
     */
    private static final String WEB_SERVER_APPLICATION_CONTEXT_CLASS_NAME =
            "org.springframework.boot.web.context.WebServerApplicationContext";

    /**
     * Referenced reflectively so this module keeps no compile-time spring-boot dependency.
     */
    private static final String WEB_SERVER_CLASS_NAME =
            "org.springframework.boot.web.server.WebServer";

    /**
     * Find the port the application's own embedded web server actually bound.
     * Note: preferred over {@link #findPort(BeanFactory)} whenever an
     * {@link ApplicationContext} is at hand: the factory-reflective variant
     * reports the <em>configured</em> port, which is {@code 0} when the server
     * was started on a random port ({@code server.port=0}). This variant asks
     * the running {@code WebServer} for its bound port, walking up the context
     * parent chain so classic child contexts resolve to their owning server
     * context. A separate management server context in that chain is skipped,
     * because its port is not the port the client registers with. When no
     * bound port can be observed (no embedded server, external deployment),
     * discovery falls back to the legacy chain and a non-positive resolution
     * fails loudly instead of registering an unusable address.
     *
     * @param applicationContext the application context the client is registering from
     * @return the positive port the owned web server bound
     * @throws ShenyuException when no usable port can be discovered
     */
    public static int findPort(final ApplicationContext applicationContext) {
        final Integer bound = findBoundWebServerPort(applicationContext);
        if (Objects.nonNull(bound) && bound > 0) {
            return bound;
        }
        try {
            return findPort(applicationContext.getAutowireCapableBeanFactory());
        } catch (ShenyuException e) {
            throw new ShenyuException(PORT_NOT_FOUND_MESSAGE, e);
        }
    }

    /**
     * Note: springboot 1.x version has been made compatible.
     * Note: springmvc with external tomcat had been made compatible.
     * Note: In this way, no matter what container is actually used, you can get the port that is actually started in the end.
     * Note: see {@code org.springframework.boot.context.embedded.AbstractConfigurableEmbeddedServletContainer#getPort()}
     * for springboot 1.x;
     * Note: see {@code org.springframework.boot.web.server.AbstractConfigurableWebServerFactory#getPort()}
     * for springboot 2.x
     *
     * @param beanFactory beanFactory
     * @return port number
     * @throws ShenyuException when can not find port
     * @deprecated use {@link #findPort(ApplicationContext)} instead. A web server
     *             factory answers with the port it was configured with, which is
     *             {@code 0} for a server started on a random port, so this
     *             variant can only report the configured value and never the
     *             bound one.
     */
    @Deprecated
    @SuppressWarnings("all")
    public static int findPort(final BeanFactory beanFactory) {
        final Integer boot2 = configuredPort(beanFactory, "org.springframework.boot.web.server.AbstractConfigurableWebServerFactory");
        if (Objects.nonNull(boot2)) {
            return boot2;
        }
        final Integer boot1 = configuredPort(beanFactory, "org.springframework.boot.context.embedded.AbstractConfigurableEmbeddedServletContainer");
        if (Objects.nonNull(boot1)) {
            return boot1;
        }
        try {
            // works for springmvc with external tomcat
            final int external = PortUtils.getPort();
            if (external > 0) {
                return external;
            }
        } catch (Exception ignored) {
        }
        throw new ShenyuException(PORT_NOT_FOUND_MESSAGE);
    }

    /**
     * Read the port a web server factory was configured with.
     *
     * @param beanFactory bean factory holding the factory bean
     * @param className   the factory class to look for
     * @return the configured port, or {@code null} when this factory is absent
     * @throws ShenyuException when the factory is configured with a non-positive port
     */
    private static Integer configuredPort(final BeanFactory beanFactory, final String className) {
        final int port;
        try {
            port = getPort(beanFactory, className);
        } catch (Exception absent) {
            return null;
        }
        if (port <= 0) {
            // A factory configured for a random port answers with the configured
            // 0, which is not a usable address. Fail loudly instead of reporting
            // it as the bound port.
            throw new ShenyuException(PORT_NOT_FOUND_MESSAGE);
        }
        return port;
    }

    /**
     * get container port.
     *
     * @param beanFactory beanFactory
     * @param className   className
     * @return container port
     */
    private static int getPort(final BeanFactory beanFactory, final String className) throws ClassNotFoundException,
            NoSuchMethodException, InvocationTargetException, IllegalAccessException {
        final Class<?> clazz = Class.forName(className);
        final Method method = clazz.getMethod("getPort");
        final Object bean = beanFactory.getBean(clazz);
        return (int) method.invoke(bean);
    }

    /**
     * get the current tomcat port number.
     * Note: This method is not supported when there are multiple instances of external Tomcat.
     *
     * @return tomcat port number
     * @throws Exception when failed to get port
     */
    public static Integer getPort() throws Exception {
        MBeanServer mBeanServer = ManagementFactory.getPlatformMBeanServer();
        Set<ObjectName> objectNames = mBeanServer.queryNames(new ObjectName("*:type=Connector,*"), null);
        if (CollectionUtils.isEmpty(objectNames)) {
            throw new IllegalStateException("Cannot get the names of MBeans controlled by the MBean server.");
        }
        //This method is not supported when there are multiple instances of external Tomcat
        if (objectNames.size() > 1) {
            throw new IllegalStateException("Not supported when there are multiple instances of external Tomcat.");
        }
        ObjectName objectName = objectNames.iterator().next();
        String protocol = String.valueOf(mBeanServer.getAttribute(objectName, "protocol"));
        String port = String.valueOf(mBeanServer.getAttribute(objectName, "port"));
        // The property name is HTTP1.1, org.apache.coyote.http11.Http11NioProtocol under linux
        if ("HTTP/1.1".equals(protocol) || "org.apache.coyote.http11.Http11NioProtocol".equals(protocol)) {
            return Integer.parseInt(port);
        }
        throw new IllegalStateException("failed to get the HTTP port of the current tomcat");
    }

    /**
     * Read the port the running web server bound from the application context
     * owning it, walking up the parent chain so classic child contexts resolve
     * to their owning server context. A separate management server context in
     * that chain is skipped, because its port is not the port the client
     * registers with. Both spring-boot types are resolved
     * reflectively because this module has no compile-time spring-boot
     * dependency.
     *
     * @param applicationContext starting context of the walk
     * @return the bound port, or {@code null} when it cannot be observed
     */
    private static Integer findBoundWebServerPort(final ApplicationContext applicationContext) {
        try {
            final Class<?> webServerApplicationContextClass = Class.forName(WEB_SERVER_APPLICATION_CONTEXT_CLASS_NAME);
            final Class<?> webServerClass = Class.forName(WEB_SERVER_CLASS_NAME);
            ApplicationContext current = applicationContext;
            for (int depth = 0; Objects.nonNull(current) && depth < MAX_CONTEXT_DEPTH; depth++) {
                if (webServerApplicationContextClass.isInstance(current)
                        && !isManagementServerContext(webServerApplicationContextClass, current)) {
                    final Object webServer = webServerApplicationContextClass
                            .getMethod("getWebServer").invoke(current);
                    if (Objects.nonNull(webServer)) {
                        return (Integer) webServerClass.getMethod("getPort").invoke(webServer);
                    }
                }
                current = current.getParent();
            }
            return null;
        } catch (ClassNotFoundException e) {
            LOG.debug("spring-boot web server classes are absent, falling back to legacy port discovery", e);
            return null;
        } catch (ReflectiveOperationException e) {
            LOG.warn("can not read the port bound by the embedded web server, falling back to legacy port discovery", e);
            return null;
        }
    }

    /**
     * Whether the context owns a separate management server, whose port is not
     * the port the client registers with. The namespace is read reflectively so
     * this module keeps no compile-time spring-boot dependency, and a context
     * that does not report a namespace is treated as an application context.
     *
     * @param webServerApplicationContextClass the spring-boot context type
     * @param current                          the context under inspection
     * @return true when the context is a management server context
     */
    private static boolean isManagementServerContext(final Class<?> webServerApplicationContextClass,
                                                      final ApplicationContext current) {
        try {
            final Object namespace = webServerApplicationContextClass.getMethod("getServerNamespace").invoke(current);
            return BoundServerPort.MANAGEMENT_NAMESPACE.equals(namespace);
        } catch (ReflectiveOperationException e) {
            LOG.debug("can not read the server namespace, treating the context as an application context", e);
            return false;
        }
    }

}
