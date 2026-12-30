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

package org.apache.shenyu.client.core.register.extractor;

import org.apache.shenyu.client.core.register.ApiBean;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

/**
 * Test cases for {@link MultiClientApiBeansExtractorImpl}.
 */
public final class MultiClientApiBeansExtractorImplTest {

    private final ApplicationContext applicationContext = mock(ApplicationContext.class);

    @Test
    public void testExtractConcatenatesEveryExtractorResult() {
        ApiBean httpBean = new ApiBean("http", "httpBean", new Object());
        ApiBean dubboBean = new ApiBean("dubbo", "dubboBean", new Object());
        ApiBean grpcBean = new ApiBean("grpc", "grpcBean", new Object());
        MultiClientApiBeansExtractorImpl extractor = new MultiClientApiBeansExtractorImpl(Arrays.asList(
                new StubExtractor("http", Collections.singletonList(httpBean)),
                new StubExtractor("dubbo", Collections.singletonList(dubboBean)),
                new StubExtractor("grpc", Collections.singletonList(grpcBean))));

        List<ApiBean> apiBeans = extractor.extract(applicationContext);

        assertEquals(3, apiBeans.size());
        assertSame(httpBean, apiBeans.get(0));
        assertSame(dubboBean, apiBeans.get(1));
        assertSame(grpcBean, apiBeans.get(2));
    }

    @Test
    public void testExtractWithoutExtractorsReturnsEmptyList() {
        MultiClientApiBeansExtractorImpl extractor = new MultiClientApiBeansExtractorImpl(Collections.emptyList());
        assertTrue(extractor.extract(applicationContext).isEmpty());
    }

    @Test
    public void testExtractSkipsEmptyExtractorResults() {
        ApiBean httpBean = new ApiBean("http", "httpBean", new Object());
        MultiClientApiBeansExtractorImpl extractor = new MultiClientApiBeansExtractorImpl(Arrays.asList(
                new StubExtractor("dubbo", Collections.emptyList()),
                new StubExtractor("http", Collections.singletonList(httpBean))));

        List<ApiBean> apiBeans = extractor.extract(applicationContext);

        assertEquals(1, apiBeans.size());
        assertSame(httpBean, apiBeans.get(0));
    }

    private static final class StubExtractor implements RpcApiBeansExtractor {

        private final String clientName;

        private final List<ApiBean> apiBeans;

        private StubExtractor(final String clientName, final List<ApiBean> apiBeans) {
            this.clientName = clientName;
            this.apiBeans = apiBeans;
        }

        @Override
        public List<ApiBean> extract(final ApplicationContext applicationContext) {
            return apiBeans;
        }

        @Override
        public String clientName() {
            return clientName;
        }
    }
}
