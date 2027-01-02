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

import com.google.common.collect.Lists;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.beans.factory.DisposableBean;
import org.springframework.context.ApplicationContext;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.BufferedOutputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Path;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.jar.JarOutputStream;
import java.util.zip.ZipEntry;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test for ShenyuLoaderServiceTest.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class ShenyuLoaderServiceTest {

    @TempDir
    private static Path folder;

    private Path path;

    @BeforeEach
    public void setUp() throws IOException, NoSuchFieldException, IllegalAccessException {
        Path jar = folder.resolve("plugin.jar");
        path = jar.getParent();
        try (FileOutputStream fos = new FileOutputStream(jar.toFile());
             BufferedOutputStream bos = new BufferedOutputStream(fos);
             JarOutputStream jos = new JarOutputStream(bos)) {
            String pluginClz = "public class DividePlugin {}";
            jos.putNextEntry(new ZipEntry("org.apache.shenyu.plugin.DividePlugin.class"));
            jos.write(pluginClz.getBytes());
            jos.closeEntry();
        }

        ApplicationContext mockApplication =
                mock(ApplicationContext.class);
        when(mockApplication.getBean("dividePlugin")).thenReturn(new Object());
        when(mockApplication.containsBean("dividePlugin")).thenReturn(true);
        SpringBeanUtils instance = SpringBeanUtils.getInstance();
        instance.setApplicationContext(mockApplication);
    }

    @Test
    public void loaderExtPluginsTest() throws NoSuchMethodException, InvocationTargetException, IllegalAccessException, NoSuchFieldException {
        final ShenyuPluginLoader loader = ShenyuPluginLoader.getInstance();
        final Field field = ShenyuPluginLoader.class.getDeclaredField("jars");
        field.setAccessible(true);
        field.set(loader, Lists.newArrayList());
        final ShenyuWebHandler shenyuWebHandler = mock(ShenyuWebHandler.class);
        final CommonPluginDataSubscriber commonPluginDataSubscriber = mock(CommonPluginDataSubscriber.class);
        final ShenyuConfig.ExtPlugin extPlugin = new ShenyuConfig.ExtPlugin();
        extPlugin.setEnabled(false);
        final ShenyuConfig shenyuConfig = new ShenyuConfig();
        shenyuConfig.setExtPlugin(extPlugin);
        new ShenyuLoaderService(shenyuWebHandler, commonPluginDataSubscriber, shenyuConfig);
        extPlugin.setEnabled(true);
        extPlugin.setPath(path.toString());
        ShenyuLoaderService shenyuLoaderService = new ShenyuLoaderService(shenyuWebHandler, commonPluginDataSubscriber, shenyuConfig);
        final Method loaderExtPlugins = ShenyuLoaderService.class.getDeclaredMethod("loadExtOrUploadPlugins", PluginData.class);
        loaderExtPlugins.setAccessible(true);
        try {
            loaderExtPlugins.invoke(shenyuLoaderService, mock(PluginData.class));

            doThrow(ShenyuException.class).when(shenyuWebHandler).putExtPlugins(any());
            loaderExtPlugins.invoke(shenyuLoaderService, mock(PluginData.class));

            extPlugin.setPath("test");
            loaderExtPlugins.invoke(shenyuLoaderService, mock(PluginData.class));
        } finally {
            shenyuLoaderService.destroy();
            ShenyuPluginLoader.getInstance().close();
        }
    }

    @Test
    public void enabledLoaderIsDestroyedWithApplicationContext() {
        ShenyuConfig config = new ShenyuConfig();
        config.getExtPlugin().setEnabled(true);
        config.getExtPlugin().setPath(folder.toString());
        AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext();
        context.registerBean(ShenyuConfig.class, () -> config);
        context.registerBean(ShenyuWebHandler.class, () -> mock(ShenyuWebHandler.class));
        context.registerBean(CommonPluginDataSubscriber.class, () -> mock(CommonPluginDataSubscriber.class));
        context.registerBean(ShenyuLoaderService.class, () -> new ShenyuLoaderService(
                context.getBean(ShenyuWebHandler.class), context.getBean(CommonPluginDataSubscriber.class), config));
        context.refresh();

        ShenyuLoaderService service = context.getBean(ShenyuLoaderService.class);
        ScheduledThreadPoolExecutor executor = (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(service, "executor");
        ScheduledFuture<?> scheduledTask = (ScheduledFuture<?>) ReflectionTestUtils.getField(service, "scheduledTask");
        assertNotNull(executor);
        assertNotNull(scheduledTask);
        assertFalse(executor.isShutdown());
        try {
            context.close();
        } finally {
            assertTrue(scheduledTask.isCancelled());
            assertTrue(executor.isShutdown());
        }

        DisposableBean disposable = (DisposableBean) service;
        assertDoesNotThrow(disposable::destroy);
        assertDoesNotThrow(disposable::destroy);
    }

    @Test
    public void disabledLoaderDoesNotCreateScheduler() {
        ShenyuConfig config = new ShenyuConfig();
        config.getExtPlugin().setEnabled(false);
        ShenyuLoaderService service = new ShenyuLoaderService(mock(ShenyuWebHandler.class),
                mock(CommonPluginDataSubscriber.class), config);

        assertNull(ReflectionTestUtils.getField(service, "executor"));
        assertNull(ReflectionTestUtils.getField(service, "scheduledTask"));
        DisposableBean disposable = (DisposableBean) service;
        assertDoesNotThrow(disposable::destroy);
    }
}
