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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.spi.ExtensionLoader;
import org.junit.jupiter.api.extension.AfterEachCallback;
import org.junit.jupiter.api.extension.BeforeEachCallback;
import org.junit.jupiter.api.extension.ExtensionContext;
import org.mockito.MockedStatic;

import java.util.Arrays;
import java.util.Collections;
import java.util.Objects;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

/**
 * JUnit 5 extension that stubs {@link ExtensionLoader} for {@link ShenyuInstanceRegisterRepository} lookups.
 */
public final class DiscoveryRepositoryLoaderExtension implements BeforeEachCallback, AfterEachCallback {

    private MockedStatic<ExtensionLoader> mockedExtensionLoader;

    private ExtensionLoader<ShenyuInstanceRegisterRepository> loader;

    @Override
    @SuppressWarnings("unchecked")
    public void beforeEach(final ExtensionContext context) {
        mockedExtensionLoader = mockStatic(ExtensionLoader.class);
        loader = mock(ExtensionLoader.class);
        mockedExtensionLoader.when(() -> ExtensionLoader.getExtensionLoader(
                ShenyuInstanceRegisterRepository.class,
                ExtensionLoader.class.getClassLoader())).thenReturn(loader);
    }

    @Override
    public void afterEach(final ExtensionContext context) {
        if (Objects.nonNull(mockedExtensionLoader)) {
            mockedExtensionLoader.close();
            mockedExtensionLoader = null;
            loader = null;
        }
    }

    /**
     * Stubs repository resolution for the given discovery type.
     *
     * @param type repository SPI name
     * @param first first repository instance to return
     * @param rest subsequent repository instances to return in order
     * @return the mocked {@link ExtensionLoader}
     */
    public ExtensionLoader<ShenyuInstanceRegisterRepository> stubRepositories(
            final String type,
            final ShenyuInstanceRegisterRepository first,
            final ShenyuInstanceRegisterRepository... rest) {
        when(loader.getExtensionClasses1()).thenReturn(Collections.singletonMap(type, ShenyuInstanceRegisterRepository.class));
        if (rest.length == 0) {
            when(loader.getJoin(type)).thenReturn(first);
        } else {
            ShenyuInstanceRegisterRepository[] remaining = Arrays.copyOf(rest, rest.length);
            when(loader.getJoin(type)).thenReturn(first, remaining);
        }
        return loader;
    }
}
