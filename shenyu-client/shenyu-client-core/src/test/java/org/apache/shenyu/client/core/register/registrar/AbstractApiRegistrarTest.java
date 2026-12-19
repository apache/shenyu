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
import org.apache.shenyu.register.common.type.DataType;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AbstractApiRegistrar}.
 */
public final class AbstractApiRegistrarTest {

    private static final String CLIENT_NAME = "http";

    private RecordingPublisher publisher;

    @BeforeEach
    public void setUp() {
        publisher = new RecordingPublisher();
    }

    @Test
    public void testDefaultPreMatchIsFalse() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, false, true, true, Collections.emptyList());
        assertFalse(registrar.preMatch(apiBean()));
    }

    @Test
    public void testRegisterPublishesParsedDefinitions() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, false, true, true,
                Collections.singletonList(new TestData("parsed")));

        registrar.register(apiBean());

        assertEquals(1, publisher.events.size());
        assertEquals("parsed", ((TestData) publisher.events.get(0)).getName());
    }

    @Test
    public void testRegisterPublishesEveryParsedRegistration() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, false, true, true,
                Arrays.asList(new TestData("first"), new TestData("second")));

        registrar.register(apiBean());

        assertEquals(2, publisher.events.size());
    }

    @Test
    public void testRegisterSkipsBeanWhenBeanDoesNotMatch() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, false, false, true,
                Collections.singletonList(new TestData("parsed")));

        registrar.register(apiBean());

        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testRegisterSkipsDefinitionsThatDoNotMatch() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, false, true, false,
                Collections.singletonList(new TestData("parsed")));

        registrar.register(apiBean());

        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testRegisterWithoutDefinitionsPublishesNothing() {
        TestRegistrar registrar = new TestRegistrar(publisher, false, true, true,
                Collections.singletonList(new TestData("parsed")));

        registrar.register(new ApiBean(CLIENT_NAME, "emptyBean", new Object()));

        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testPreMatchWithoutPreParseThrowsUnsupportedOperation() throws NoSuchMethodException {
        TestRegistrar registrar = new TestRegistrar(publisher, true, true, true,
                Collections.singletonList(new TestData("parsed")));

        assertThrows(UnsupportedOperationException.class, () -> registrar.register(apiBean()));
        assertTrue(publisher.events.isEmpty());
    }

    @Test
    public void testPreParseListDelegatesToPreParseByDefault() throws NoSuchMethodException {
        PreParseRegistrar registrar = new PreParseRegistrar(publisher);

        registrar.register(apiBean());

        assertEquals(1, publisher.events.size());
        assertEquals("pre", ((TestData) publisher.events.get(0)).getName());
        assertFalse(registrar.parsed);
    }

    @Test
    public void testPreParseListCanReturnMultipleRegistrations() throws NoSuchMethodException {
        PreParseListRegistrar registrar = new PreParseListRegistrar(publisher);

        registrar.register(apiBean());

        assertEquals(2, publisher.events.size());
        assertFalse(registrar.parsed);
    }

    private static ApiBean apiBean() throws NoSuchMethodException {
        Method method = Object.class.getDeclaredMethod("toString");
        ApiBean.ApiDefinition definition = new ApiBean.ApiDefinition(method);
        return new ApiBean(CLIENT_NAME, "testBean", new Object(), Collections.singletonList(definition));
    }

    private static class TestRegistrar extends AbstractApiRegistrar<TestData> {

        private final boolean preMatch;

        private final boolean matchBean;

        private final boolean matchDefinition;

        private final List<TestData> parsed;

        TestRegistrar(final ShenyuClientRegisterEventPublisher publisher, final boolean preMatch,
                              final boolean matchBean, final boolean matchDefinition, final List<TestData> parsed) {
            super(publisher);
            this.preMatch = preMatch;
            this.matchBean = matchBean;
            this.matchDefinition = matchDefinition;
            this.parsed = parsed;
        }

        @Override
        protected Boolean preMatch(final ApiBean apiBean) {
            return preMatch;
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
        protected List<TestData> parse(final ApiBean.ApiDefinition apiDefinition) {
            return parsed;
        }
    }

    private static final class PreParseRegistrar extends TestRegistrar {

        private boolean parsed;

        private PreParseRegistrar(final ShenyuClientRegisterEventPublisher publisher) {
            super(publisher, true, true, true, Collections.singletonList(new TestData("parsed")));
        }

        @Override
        protected TestData preParse(final ApiBean apiBean) {
            return new TestData("pre");
        }

        @Override
        protected List<TestData> parse(final ApiBean.ApiDefinition apiDefinition) {
            parsed = true;
            return super.parse(apiDefinition);
        }
    }

    private static final class PreParseListRegistrar extends TestRegistrar {

        private boolean parsed;

        private PreParseListRegistrar(final ShenyuClientRegisterEventPublisher publisher) {
            super(publisher, true, true, true, Collections.singletonList(new TestData("parsed")));
        }

        @Override
        protected List<TestData> preParseList(final ApiBean apiBean) {
            return Arrays.asList(new TestData("preFirst"), new TestData("preSecond"));
        }

        @Override
        protected List<TestData> parse(final ApiBean.ApiDefinition apiDefinition) {
            parsed = true;
            return super.parse(apiDefinition);
        }
    }

    private static final class TestData implements DataTypeParent {

        private final String name;

        private TestData(final String name) {
            this.name = name;
        }

        String getName() {
            return name;
        }

        @Override
        public DataType getType() {
            return DataType.META_DATA;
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
