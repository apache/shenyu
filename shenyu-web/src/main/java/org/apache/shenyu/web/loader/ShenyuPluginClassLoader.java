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

package org.apache.shenyu.web.loader;

import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.spi.ExtensionLoader;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.asm.ClassReader;
import org.springframework.beans.factory.config.BeanDefinition;
import org.springframework.beans.factory.support.GenericBeanDefinition;
import org.springframework.stereotype.Component;
import org.springframework.stereotype.Service;

import java.io.ByteArrayInputStream;
import java.io.Closeable;
import java.io.InputStream;
import java.lang.annotation.Annotation;
import java.net.MalformedURLException;
import java.net.URL;
import java.net.URLConnection;
import java.net.URLStreamHandler;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Enumeration;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.ReentrantLock;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * ShenyuUploadPluginClassLoader.
 */
public final class ShenyuPluginClassLoader extends ClassLoader implements Closeable {
    private static final Logger LOG = LoggerFactory.getLogger(ShenyuPluginClassLoader.class);

    private static final AtomicLong GENERATION = new AtomicLong();

    static {
        registerAsParallelCapable();
    }

    private final ReentrantLock lock = new ReentrantLock();

    private final Map<String, Class<?>> classCache = new ConcurrentHashMap<>();

    private final Map<String, byte[]> resourceCache = new ConcurrentHashMap<>();

    private final Set<String> registeredBeanNames = ConcurrentHashMap.newKeySet();

    private final long generation = GENERATION.incrementAndGet();

    private final Set<String> loadedPluginNames = ConcurrentHashMap.newKeySet();

    private final Object leaseMonitor = new Object();

    private int activeLeases;

    private boolean retired;

    private final AtomicBoolean closed = new AtomicBoolean();

    private final Set<String> loadedBeanClasses = ConcurrentHashMap.newKeySet();

    private final PluginJarParser.PluginJar pluginJar;

    private final Set<String> requiredClasses;

    public ShenyuPluginClassLoader(final PluginJarParser.PluginJar pluginJar) {
        this(pluginJar, Set.of());
    }

    /**
     * Instantiates a class loader that replaces another one.
     *
     * @param pluginJar plugin jar
     * @param requiredClasses classes that must not be skipped if the jar has them, because the replaced loader uses them
     */
    ShenyuPluginClassLoader(final PluginJarParser.PluginJar pluginJar, final Set<String> requiredClasses) {
        super(ShenyuPluginClassLoader.class.getClassLoader());
        this.pluginJar = pluginJar;
        this.requiredClasses = requiredClasses;
    }

    /**
     * checkExistence.
     *
     * @param className className.
     * @return existence
     */
    private boolean checkExistence(final String className) {
        try {
            return Objects.nonNull(this.getParent().loadClass(className));
        } catch (ClassNotFoundException cfe) {
            return false;
        }
    }

    /**
     * loadUploadedJarResourcesList.
     *
     * @return the list
     */
    public List<ShenyuLoaderResult> loadUploadedJarPlugins() {
        List<ShenyuLoaderResult> results = new ArrayList<>();
        Set<String> names = pluginJar.getClazzMap().keySet();
        names.forEach(className -> {
            Object instance;
            try {
                instance = getOrCreateSpringBean(className);
                if (Objects.nonNull(instance)) {
                    ShenyuLoaderResult result = buildResult(instance);
                    results.add(result);
                    loadedBeanClasses.add(className);
                    if (Objects.nonNull(result.getShenyuPlugin())) {
                        loadedPluginNames.add(result.getShenyuPlugin().named());
                    }
                    LOG.info("The class successfully loaded into a upload-Jar-plugin {} is registered as a spring bean", className);
                }
            } catch (ClassNotFoundException | IllegalAccessException | InstantiationException e) {
                LOG.warn("Registering upload-Jar-plugins succeeds spring bean fails:{}", className, e);
            } catch (LinkageError e) {
                if (requiredClasses.contains(className) || isPluginClass(className, new HashSet<>())) {
                    throw new ShenyuException("The class " + className + " of the plugin jar cannot be loaded", e);
                }
                // A bundled library can have classes for an optional dependency that is not in the jar.
                LOG.warn("The class {} of the plugin jar is skipped because it cannot be loaded", className, e);
            }
        });
        return results;
    }

    @Override
    public InputStream getResourceAsStream(final String name) {
        byte[] cacheByte = resourceCache.get(name);
        if (Objects.nonNull(cacheByte)) {
            return new ByteArrayInputStream(cacheByte);
        }
        byte[] bytes = pluginJar.getResourceMap().get(name);
        if (Objects.nonNull(bytes)) {
            resourceCache.put(name, bytes);
            return new ByteArrayInputStream(bytes);
        }
        return super.getResourceAsStream(name);
    }

    @Override
    protected URL findResource(final String name) {
        byte[] bytes = pluginJar.getResourceMap().get(name);
        if (Objects.isNull(bytes)) {
            return null;
        }
        try {
            return new URL(null, "memory:" + System.identityHashCode(this) + "/" + name, new URLStreamHandler() {
                @Override
                protected URLConnection openConnection(final URL url) {
                    return new URLConnection(url) {
                        @Override
                        public void connect() {
                        }

                        @Override
                        public InputStream getInputStream() {
                            return new ByteArrayInputStream(bytes);
                        }
                    };
                }
            });
        } catch (MalformedURLException ex) {
            throw new IllegalStateException("Unable to expose plugin resource " + name, ex);
        }
    }

    @Override
    protected Enumeration<URL> findResources(final String name) {
        URL resource = findResource(name);
        return Objects.isNull(resource) ? Collections.emptyEnumeration() : Collections.enumeration(Collections.singleton(resource));
    }

    @Override
    protected Class<?> findClass(final String name) throws ClassNotFoundException {
        if (ability(name)) {
            return this.getParent().loadClass(name);
        }
        Class<?> clazz = classCache.get(name);
        if (Objects.nonNull(clazz)) {
            return clazz;
        }
        synchronized (this) {
            clazz = classCache.get(name);
            if (Objects.isNull(clazz)) {
                // support base64Jar
                if (pluginJar.getClazzMap().containsKey(name) && !checkExistence(name)) {
                    byte[] bytes = pluginJar.getClazzMap().get(name);
                    clazz = defineClass(name, bytes, 0, bytes.length);
                    classCache.put(name, clazz);
                    return clazz;
                }
            }
        }
        throw new ClassNotFoundException(String.format("Class name is %s not found.", name));
    }

    /**
     * Acquire an execution lease preventing {@link #retire()} from closing this loader while
     * in-flight requests still reference its plugin instances.
     *
     * @return idempotent closeable handle releasing this lease
     * @throws IllegalStateException when this loader has already been retired or closed
     */
    public AutoCloseable acquireLease() {
        synchronized (leaseMonitor) {
            if (retired || closed.get()) {
                throw new IllegalStateException("Plugin class loader has been retired and can no longer execute plugins");
            }
            activeLeases++;
        }
        AtomicBoolean released = new AtomicBoolean();
        return () -> {
            if (!released.compareAndSet(false, true)) {
                return;
            }
            boolean shouldClose = false;
            synchronized (leaseMonitor) {
                activeLeases--;
                if (activeLeases == 0 && retired) {
                    shouldClose = true;
                }
            }
            if (shouldClose) {
                close();
            }
        };
    }

    /**
     * Mark this class loader as retired and close it immediately when no active execution
     * leases remain; otherwise close it automatically when the final lease releases.
     */
    public void retire() {
        boolean shouldClose = false;
        synchronized (leaseMonitor) {
            retired = true;
            if (activeLeases == 0) {
                shouldClose = true;
            }
        }
        if (shouldClose) {
            close();
        }
    }

    /**
     * Whether this class loader has been marked retired.
     *
     * @return true when retired
     */
    public boolean isRetired() {
        synchronized (leaseMonitor) {
            return retired;
        }
    }

    /**
     * Whether this class loader has completed closing and released its beans and SPI loaders.
     *
     * @return true when closed
     */
    public boolean isClosed() {
        return closed.get();
    }

    /**
     * Gets the number of active execution leases pinning this loader.
     *
     * @return active lease count
     */
    public int getActiveLeaseCount() {
        synchronized (leaseMonitor) {
            return activeLeases;
        }
    }

    @Override
    public void close() {
        if (!closed.compareAndSet(false, true)) {
            return;
        }
        synchronized (leaseMonitor) {
            retired = true;
        }
        ExtensionLoader.removeExtensionLoaders(this);
        for (String beanName : registeredBeanNames) {
            SpringBeanUtils.getInstance().destroyBeanByName(beanName);
        }
        registeredBeanNames.clear();
    }

    private <T> T getOrCreateSpringBean(final String className) throws ClassNotFoundException, IllegalAccessException, InstantiationException {
        String beanName = getPluginBeanName(className);
        if (SpringBeanUtils.getInstance().existBeanByName(beanName)) {
            T inst = SpringBeanUtils.getInstance().getBeanByName(beanName);
            // if the class is loaded by other classloader, then reload it
            if (Objects.nonNull(inst) && !isLoadedByOtherClassLoader(inst)) {
                return inst;
            }
        }
        lock.lock();
        try {
            T inst = SpringBeanUtils.getInstance().getBeanByName(beanName);
            if (Objects.isNull(inst) || isLoadedByOtherClassLoader(inst)) {
                Class<?> clazz = Class.forName(className, false, this);
                //Exclude ShenyuPlugin subclass and PluginDataHandler subclass
                // without adding @Component @Service annotation
                boolean next = ShenyuPlugin.class.isAssignableFrom(clazz)
                        || PluginDataHandler.class.isAssignableFrom(clazz);
                if (!next) {
                    Annotation[] annotations = clazz.getAnnotations();
                    next = Arrays.stream(annotations).anyMatch(e -> e.annotationType().equals(Component.class)
                            || e.annotationType().equals(Service.class));
                }
                if (next) {
                    GenericBeanDefinition beanDefinition = new GenericBeanDefinition();
                    beanDefinition.setBeanClassName(className);
                    beanDefinition.setAutowireCandidate(true);
                    beanDefinition.setRole(BeanDefinition.ROLE_INFRASTRUCTURE);
                    SpringBeanUtils.getInstance().registerBean(beanName, beanDefinition, this);
                    registeredBeanNames.add(beanName);
                    inst = SpringBeanUtils.getInstance().getBeanByName(beanName);
                }
            }
            return inst;
        } finally {
            lock.unlock();
        }
    }

    /**
     * whether the class is loaded by other classloader.
     *
     * @param inst instance
     * @param <T>  the type parameter
     * @return boolean
     */
    private <T> boolean isLoadedByOtherClassLoader(final T inst) {
        return !inst.getClass().getClassLoader().equals(this);
    }

    String getPluginBeanName(final String className) {
        String pluginKey = Optional.ofNullable(pluginJar.getAbsolutePath()).orElse(pluginJar.getJarKey());
        return pluginKey + "#" + generation + "#" + className;
    }

    /**
     * Find out whether a class that cannot be loaded is a plugin or a plugin data handler.
     *
     * @param className name of a class, or of a parent class or interface
     * @param visited names that were already checked, because the class can be its own parent
     * @return whether the class has one of these types
     */
    private boolean isPluginClass(final String className, final Set<String> visited) {
        if (!visited.add(className)) {
            return false;
        }
        try {
            // the parent loader comes first, as it does when a class is loaded
            Class<?> clazz = Class.forName(className, false, getParent());
            return ShenyuPlugin.class.isAssignableFrom(clazz) || PluginDataHandler.class.isAssignableFrom(clazz);
        } catch (ClassNotFoundException | LinkageError e) {
            return readParentNames(className).stream().anyMatch(name -> isPluginClass(name, visited));
        }
    }

    /**
     * Read the names of the parent class and the interfaces from a class file of the plugin jar.
     *
     * @param className class name
     * @return the names, empty if the jar does not have the class or its class file is damaged
     */
    private List<String> readParentNames(final String className) {
        byte[] bytes = pluginJar.getClazzMap().get(className);
        if (Objects.isNull(bytes)) {
            return Collections.emptyList();
        }
        try {
            ClassReader reader = new ClassReader(bytes);
            return Stream.concat(Stream.ofNullable(reader.getSuperName()), Arrays.stream(reader.getInterfaces()))
                    .map(name -> name.replace('/', '.'))
                    .collect(Collectors.toList());
        } catch (IllegalArgumentException | IndexOutOfBoundsException e) {
            return Collections.emptyList();
        }
    }

    private ShenyuLoaderResult buildResult(final Object instance) {
        ShenyuLoaderResult result = new ShenyuLoaderResult();
        if (instance instanceof ShenyuPlugin) {
            result.setShenyuPlugin((ShenyuPlugin) instance);
        } else if (instance instanceof PluginDataHandler) {
            result.setPluginDataHandler((PluginDataHandler) instance);
        }
        return result;
    }

    private boolean ability(final String name) {
        return !pluginJar.getClazzMap().containsKey(name);
    }

    /**
     * compareVersion.
     *
     * @param version version
     * @return boolean
     */
    public boolean compareVersion(final String version) {
        return Objects.equals(pluginJar.getVersion(), version);
    }

    /**
     * Get loaded plugin names.
     *
     * @return loaded plugin names
     */
    public Set<String> getLoadedPluginNames() {
        return Set.copyOf(loadedPluginNames);
    }

    Set<String> getLoadedBeanClasses() {
        return Set.copyOf(loadedBeanClasses);
    }

}
