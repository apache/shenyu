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

package org.apache.shenyu.client.core.register.registrar;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AbstractApiMetaRegistrar}.
 */
public final class AbstractApiMetaRegistrarTest {

    private static final String CLIENT_NAME = "http";

    private RecordingPublisher publisher;

    @BeforeEach
    public void setUp() {
        publisher = new RecordingPublisher();
    }

    @Test
    public void testRegisterPublishesMetaDataForEveryDefinition() throws NoSuchMethodException {
        TestApiMetaRegistrar registrar = new TestApiMetaRegistrar(publisher, false);

        registrar.register(apiBean("toString", "hashCode"));

        assertEquals(2, publisher.events.size());
        MetaDataRegisterDTO first = assertInstanceOf(MetaDataRegisterDTO.class, publisher.events.get(0));
        MetaDataRegisterDTO second = assertInstanceOf(MetaDataRegisterDTO.class, publisher.events.get(1));
        assertEquals("toString", first.getPath());
        assertEquals("hashCode", second.getPath());
        assertEquals(CLIENT_NAME, first.getRpcType());
    }

    @Test
    public void testRegisterSkipsDefinitionsThatDoNotMatch() throws NoSuchMethodException {
        TestApiMetaRegistrar registrar = new TestApiMetaRegistrar(publisher, false);
        registrar.matchDefinition = false;

        registrar.register(apiBean("toString"));

        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testRegisterSkipsBeanThatDoesNotMatch() throws NoSuchMethodException {
        TestApiMetaRegistrar registrar = new TestApiMetaRegistrar(publisher, false);
        registrar.matchBean = false;

        registrar.register(apiBean("toString"));

        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testPreMatchPublishesPreParsedMetaData() throws NoSuchMethodException {
        TestApiMetaRegistrar registrar = new TestApiMetaRegistrar(publisher, true);

        registrar.register(apiBean("toString"));

        assertEquals(1, publisher.events.size());
        MetaDataRegisterDTO dto = assertInstanceOf(MetaDataRegisterDTO.class, publisher.events.get(0));
        assertEquals("/pre", dto.getPath());
        assertFalse(registrar.parsed);
    }

    @Test
    public void testRegisterDataTypeDefaultsToDataTypeParent() {
        TestApiMetaRegistrar registrar = new TestApiMetaRegistrar(publisher, false);
        assertEquals(DataTypeParent.class, registrar.registerDataType());
    }

    private static ApiBean apiBean(final String... methodNames) throws NoSuchMethodException {
        List<ApiBean.ApiDefinition> definitions = new ArrayList<>();
        for (String methodName : methodNames) {
            Method method = Object.class.getDeclaredMethod(methodName);
            definitions.add(new ApiBean.ApiDefinition(method));
        }
        return new ApiBean(CLIENT_NAME, "testBean", new Object(), definitions);
    }

    private static final class TestApiMetaRegistrar extends AbstractApiMetaRegistrar {

        private final boolean preMatch;

        private boolean matchBean = true;

        private boolean matchDefinition = true;

        private boolean parsed;

        private TestApiMetaRegistrar(final ShenyuClientRegisterEventPublisher publisher, final boolean preMatch) {
            super(publisher);
            this.preMatch = preMatch;
        }

        @Override
        protected Boolean preMatch(final ApiBean apiBean) {
            return preMatch;
        }

        @Override
        protected MetaDataRegisterDTO preParse(final ApiBean apiBean) {
            return MetaDataRegisterDTO.builder().path("/pre").rpcType(CLIENT_NAME).build();
        }

        @Override
        protected Boolean match(final ApiBean apiBean) {
            return matchBean;
        }

        @Override
        protected Boolean match(final ApiBean.ApiDefinition apiDefinition) {
            return matchDefinition;
        }

        @Override
        protected List<MetaDataRegisterDTO> parse(final ApiBean.ApiDefinition apiDefinition) {
            parsed = true;
            return Collections.singletonList(MetaDataRegisterDTO.builder()
                    .path(apiDefinition.getApiMethodName())
                    .rpcType(CLIENT_NAME)
                    .build());
        }
    }

    private static final class RecordingPublisher extends ShenyuClientRegisterEventPublisher {

        private final List<DataTypeParent> events = new ArrayList<>();

        @Override
        public void start(final ShenyuClientRegisterRepository shenyuClientRegisterRepository) {
        }

        @Override
        public void publishEvent(final DataTypeParent data) {
            events.add(data);
        }
    }
}
