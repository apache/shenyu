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

import net.bytebuddy.ByteBuddy;
import net.bytebuddy.implementation.FixedValue;
import net.bytebuddy.implementation.StubMethod;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.objectweb.asm.ClassWriter;
import org.objectweb.asm.Opcodes;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.Constructor;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Base64;
import java.util.List;
import java.util.Set;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;

import static net.bytebuddy.matcher.ElementMatchers.isAbstract;
import static net.bytebuddy.matcher.ElementMatchers.named;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;

class ModuleDescriptorLoadingTest {

    private static final String PLUGIN_CLASS = "fixture.modular.ModularPlugin";

    @TempDir
    private Path directory;

    private ApplicationContext previousContext;

    private GenericApplicationContext context;

    @BeforeEach
    void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        context = new GenericApplicationContext();
        context.refresh();
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @AfterEach
    void tearDown() {
        context.close();
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
    }

    @ParameterizedTest
    @ValueSource(strings = {"module-info.class", "META-INF/versions/9/module-info.class"})
    void uploadedJarShouldLoadPluginAndPreserveDescriptorResource(final String descriptorPath) throws IOException {
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar(descriptorPath));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
            assertEquals(Set.of(PLUGIN_CLASS), pluginJar.getClazzMap().keySet());
            try (InputStream descriptor = loader.getResourceAsStream(descriptorPath)) {
                assertNotNull(descriptor);
                assertArrayEquals(createDescriptor(), descriptor.readAllBytes());
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"module-info.class", "META-INF/versions/9/module-info.class"})
    void extensionJarShouldLoadPlugin(final String descriptorPath) throws IOException {
        Files.write(directory.resolve("plugin.jar"), createJar(descriptorPath));
        Object previousPaths = ReflectionTestUtils.getField(ShenyuExtPathPluginJarLoader.class, "pluginJarName");
        try {
            ReflectionTestUtils.setField(ShenyuExtPathPluginJarLoader.class, "pluginJarName", Set.of());
            List<PluginJarParser.PluginJar> jars = ShenyuExtPathPluginJarLoader.loadExtendPlugins(directory.toString()).getPluginJars();
            assertEquals(1, jars.size());
            try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(jars.get(0))) {
                assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
            }
        } finally {
            ReflectionTestUtils.setField(ShenyuExtPathPluginJarLoader.class, "pluginJarName", previousPaths);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"module-info.class", "META-INF/versions/9/module-info.class"})
    void legacyUploadedJarShouldLoadPlugin(final String descriptorPath) throws IOException, ReflectiveOperationException {
        String encodedJar = Base64.getEncoder().encodeToString(createJar(descriptorPath));
        try (ShenyuPluginLoader loader = createLegacyLoader()) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(List.of(encodedJar)), loader);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"module-info.class", "META-INF/versions/9/module-info.class"})
    void legacyExtensionJarShouldLoadPlugin(final String descriptorPath) throws IOException, ReflectiveOperationException {
        Files.write(directory.resolve("plugin.jar"), createJar(descriptorPath));
        try (ShenyuPluginLoader loader = createLegacyLoader()) {
            assertPluginLoaded(loader.loadExtendPlugins(directory.toString()), loader);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"fixture/modular/OptionalSupport.class", "META-INF/versions/9/fixture/modular/OptionalSupport.class"})
    void jarShouldLoadPluginNextToAClassThatCannotBeLoaded(final String classPath) throws IOException {
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar(classPath, createClassWithMissingParent()));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
        }
    }

    private void assertPluginLoaded(final List<ShenyuLoaderResult> results, final ClassLoader loader) {
        assertEquals(1, results.size());
        ShenyuPlugin plugin = results.get(0).getShenyuPlugin();
        assertNotNull(plugin);
        assertEquals("modular-plugin", plugin.named());
        assertSame(loader, plugin.getClass().getClassLoader());
    }

    private ShenyuPluginLoader createLegacyLoader() throws ReflectiveOperationException {
        Constructor<ShenyuPluginLoader> constructor = ShenyuPluginLoader.class.getDeclaredConstructor();
        constructor.setAccessible(true);
        return constructor.newInstance();
    }

    private byte[] createJar(final String descriptorPath) throws IOException {
        return createJar(descriptorPath, createDescriptor());
    }

    private byte[] createJar(final String entryPath, final byte[] entry) throws IOException {
        byte[] plugin = new ByteBuddy().subclass(Object.class)
                .implement(ShenyuPlugin.class).name(PLUGIN_CLASS)
                .method(isAbstract()).intercept(StubMethod.INSTANCE)
                .method(named("named")).intercept(FixedValue.value("modular-plugin"))
                .make().getBytes();
        Manifest manifest = new Manifest();
        manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        manifest.getMainAttributes().put(Attributes.Name.MULTI_RELEASE, "true");
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try (JarOutputStream jar = new JarOutputStream(output, manifest)) {
            writeEntry(jar, entryPath, entry);
            writeEntry(jar, PLUGIN_CLASS.replace('.', '/') + ".class", plugin);
            writeEntry(jar, "META-INF/maven/fixture/modular-plugin/pom.properties",
                    "groupId=fixture\nartifactId=modular-plugin\nversion=1.0\n".getBytes(StandardCharsets.UTF_8));
        }
        return output.toByteArray();
    }

    private byte[] createClassWithMissingParent() {
        ClassWriter writer = new ClassWriter(0);
        writer.visit(Opcodes.V17, Opcodes.ACC_PUBLIC, "fixture/modular/OptionalSupport", null, "missing/OptionalLibrary", null);
        writer.visitEnd();
        return writer.toByteArray();
    }

    private byte[] createDescriptor() {
        ClassWriter writer = new ClassWriter(0);
        writer.visit(Opcodes.V9, Opcodes.ACC_MODULE, "module-info", null, null, null);
        writer.visitModule("fixture.plugin", 0, null).visitRequire("java.base", Opcodes.ACC_MANDATED, null);
        writer.visitEnd();
        return writer.toByteArray();
    }

    private void writeEntry(final JarOutputStream jar, final String name, final byte[] bytes) throws IOException {
        jar.putNextEntry(new JarEntry(name));
        jar.write(bytes);
        jar.closeEntry();
    }
}
