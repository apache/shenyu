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
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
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
import java.util.Arrays;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static net.bytebuddy.matcher.ElementMatchers.isAbstract;
import static net.bytebuddy.matcher.ElementMatchers.named;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ModuleDescriptorLoadingTest {

    private static final String PLUGIN_CLASS = "fixture.modular.ModularPlugin";

    private static final String OPTIONAL_CLASS = "fixture.modular.OptionalSupport";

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

    @Test
    void jarShouldLoadPluginNextToAClassThatCannotBeLoaded() throws IOException {
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar("fixture/modular/OptionalSupport.class", createClassWithMissingParent(OPTIONAL_CLASS)));
        assertEquals(Set.of(PLUGIN_CLASS, OPTIONAL_CLASS), pluginJar.getClazzMap().keySet());
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
            assertThrows(NoClassDefFoundError.class, () -> loader.loadClass(OPTIONAL_CLASS));
        }
    }

    @Test
    void jarShouldKeepAClassForAnotherJavaReleaseAsResource() throws IOException {
        String path = "META-INF/versions/9/fixture/modular/OptionalSupport.class";
        byte[] versioned = createClassWithMissingParent(OPTIONAL_CLASS);
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar(path, versioned));
        assertEquals(Set.of(PLUGIN_CLASS), pluginJar.getClazzMap().keySet());
        assertArrayEquals(versioned, pluginJar.getResourceMap().get(path));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
        }
    }

    @Test
    void legacyUploadedJarShouldLoadPluginNextToAClassThatCannotBeLoaded() throws IOException, ReflectiveOperationException {
        byte[] jar = createJar("fixture/modular/OptionalSupport.class", createClassWithMissingParent(OPTIONAL_CLASS));
        try (ShenyuPluginLoader loader = createLegacyLoader()) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(List.of(Base64.getEncoder().encodeToString(jar))), loader);
        }
    }

    @Test
    void legacyExtensionJarShouldLoadPluginNextToAClassThatCannotBeLoaded() throws IOException, ReflectiveOperationException {
        Files.write(directory.resolve("plugin.jar"), createJar("fixture/modular/OptionalSupport.class", createClassWithMissingParent(OPTIONAL_CLASS)));
        try (ShenyuPluginLoader loader = createLegacyLoader()) {
            assertPluginLoaded(loader.loadExtendPlugins(directory.toString()), loader);
        }
    }

    @Test
    void jarWithAPluginThatCannotBeLoadedShouldBeRejected() throws IOException {
        byte[] plugin = createClassWithMissingParent("fixture.modular.OtherPlugin", "org/apache/shenyu/plugin/api/ShenyuPlugin");
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar("fixture/modular/OtherPlugin.class", plugin));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            ShenyuException exception = assertThrows(ShenyuException.class, loader::loadUploadedJarPlugins);
            assertTrue(exception.getMessage().contains("fixture.modular.OtherPlugin"));
        }
    }

    @ParameterizedTest
    @ValueSource(classes = {ShenyuPlugin.class, PluginDataHandler.class})
    void jarWithItsOwnCopyOfThePluginTypeShouldBeRejected(final Class<?> pluginType) throws IOException {
        byte[] plugin = createClassWithMissingParent("fixture.modular.OtherPlugin", pluginType.getName().replace('.', '/'));
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar("1.0",
                Map.of("fixture.modular.OtherPlugin", plugin, pluginType.getName(), readClassFile(pluginType))));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            RuntimeException exception = assertThrows(RuntimeException.class, loader::loadUploadedJarPlugins);
            assertEquals("The class fixture.modular.OtherPlugin of the plugin jar cannot be loaded", exception.getMessage());
        }
    }

    @Test
    void jarShouldLoadPluginNextToClassesThatExtendEachOther() throws IOException {
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar("1.0", Map.of(PLUGIN_CLASS, createPlugin(),
                "fixture.modular.First", createClass("fixture.modular.First", "fixture/modular/Second"),
                "fixture.modular.Second", createClass("fixture.modular.Second", "fixture/modular/First"))));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
            assertThrows(ClassCircularityError.class, () -> loader.loadClass("fixture.modular.First"));
        }
    }

    @ParameterizedTest
    @MethodSource("damagedClassFiles")
    void jarShouldLoadPluginNextToADamagedClassFile(final byte[] classFile) throws IOException {
        PluginJarParser.PluginJar pluginJar = PluginJarParser.parseJar(createJar("fixture/modular/OptionalSupport.class", classFile));
        try (ShenyuPluginClassLoader loader = new ShenyuPluginClassLoader(pluginJar)) {
            assertPluginLoaded(loader.loadUploadedJarPlugins(), loader);
            assertThrows(ClassFormatError.class, () -> loader.loadClass(OPTIONAL_CLASS));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"org/apache/shenyu/plugin/api/ShenyuPlugin", "missing/PluginInterface"})
    void uploadShouldKeepThePluginIfItsNewVersionCannotBeLoaded(final String pluginInterface) throws IOException {
        ShenyuConfig config = new ShenyuConfig();
        config.getExtPlugin().setEnabled(false);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(), null, config);
        ShenyuLoaderService service = new ShenyuLoaderService(webHandler,
                new CommonPluginDataSubscriber(List.of(), config.getSelectorMatchCache(), config.getRuleMatchCache()), config);
        byte[] handler = new ByteBuddy().subclass(Object.class).implement(PluginDataHandler.class).name("fixture.modular.ModularHandler")
                .method(named("pluginNamed")).intercept(FixedValue.value("modular-plugin")).make().getBytes();
        try {
            service.loadExtOrUploadPlugins(upload(createJar("1.0", Map.of(PLUGIN_CLASS, createPlugin()))));
            List<ShenyuPlugin> plugins = List.copyOf(webHandler.getPlugins());
            assertEquals(1, plugins.size());

            service.loadExtOrUploadPlugins(upload(createJar("2.0", Map.of(PLUGIN_CLASS, createClassWithMissingParent(PLUGIN_CLASS, pluginInterface),
                    "fixture.modular.ModularHandler", handler))));

            assertEquals(plugins, webHandler.getPlugins());
            assertTrue(ShenyuPluginClassLoaderHolder.getSingleton().hasPluginClassLoader("fixture:modular-plugin", "1.0"));
        } finally {
            ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader("fixture:modular-plugin");
        }
    }

    private static Stream<byte[]> damagedClassFiles() {
        byte[] classFile = createClass(OPTIONAL_CLASS, "java/lang/Object");
        byte[] newerRelease = classFile.clone();
        newerRelease[6] = 1;
        return Stream.of(new byte[0], Arrays.copyOf(classFile, 12), Arrays.copyOf(classFile, classFile.length - 8), newerRelease);
    }

    private static byte[] createClass(final String className, final String parent, final String... interfaces) {
        ClassWriter writer = new ClassWriter(0);
        writer.visit(Opcodes.V17, Opcodes.ACC_PUBLIC, className.replace('.', '/'), null, parent, interfaces);
        writer.visitEnd();
        return writer.toByteArray();
    }

    private byte[] readClassFile(final Class<?> type) throws IOException {
        try (InputStream classFile = type.getClassLoader().getResourceAsStream(type.getName().replace('.', '/') + ".class")) {
            return classFile.readAllBytes();
        }
    }

    private PluginData upload(final byte[] jar) {
        PluginData pluginData = new PluginData();
        pluginData.setPluginJar(Base64.getEncoder().encodeToString(jar));
        return pluginData;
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
        return createJarOfEntries("1.0", Map.of(entryPath, entry, PLUGIN_CLASS.replace('.', '/') + ".class", createPlugin()));
    }

    private byte[] createJar(final String version, final Map<String, byte[]> classes) throws IOException {
        return createJarOfEntries(version, classes.entrySet().stream()
                .collect(Collectors.toMap(entry -> entry.getKey().replace('.', '/') + ".class", Map.Entry::getValue)));
    }

    private byte[] createJarOfEntries(final String version, final Map<String, byte[]> entries) throws IOException {
        Manifest manifest = new Manifest();
        manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        manifest.getMainAttributes().put(Attributes.Name.MULTI_RELEASE, "true");
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try (JarOutputStream jar = new JarOutputStream(output, manifest)) {
            for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
                writeEntry(jar, entry.getKey(), entry.getValue());
            }
            writeEntry(jar, "META-INF/maven/fixture/modular-plugin/pom.properties",
                    ("groupId=fixture\nartifactId=modular-plugin\nversion=" + version + "\n").getBytes(StandardCharsets.UTF_8));
        }
        return output.toByteArray();
    }

    private byte[] createPlugin() {
        return new ByteBuddy().subclass(Object.class)
                .implement(ShenyuPlugin.class).name(PLUGIN_CLASS)
                .method(isAbstract()).intercept(StubMethod.INSTANCE)
                .method(named("named")).intercept(FixedValue.value("modular-plugin"))
                .make().getBytes();
    }

    private byte[] createClassWithMissingParent(final String className, final String... interfaces) {
        return createClass(className, "missing/OptionalLibrary", interfaces);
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
