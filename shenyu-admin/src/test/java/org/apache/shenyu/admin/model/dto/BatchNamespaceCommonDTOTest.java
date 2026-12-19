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

package org.apache.shenyu.admin.model.dto;

import jakarta.validation.Validation;
import jakarta.validation.Validator;
import jakarta.validation.ValidatorFactory;
import org.apache.shenyu.admin.mapper.NamespaceMapper;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;

import java.util.Arrays;
import java.util.Collections;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.empty;
import static org.hamcrest.Matchers.is;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Validation contract of the shared batch-delete payload, exercised by the
 * selector, rule, meta-data and namespace-plugin batch delete endpoints.
 */
public final class BatchNamespaceCommonDTOTest {

    private Validator validator;

    private NamespaceMapper namespaceMapper;

    @BeforeEach
    public void setUp() {
        final ValidatorFactory factory = Validation.buildDefaultValidatorFactory();
        validator = factory.getValidator();
        namespaceMapper = mock(NamespaceMapper.class);
        when(namespaceMapper.existed("default")).thenReturn(true);
        SpringBeanUtils.getInstance().setApplicationContext(mock(ConfigurableApplicationContext.class));
        when(SpringBeanUtils.getInstance().getBean(NamespaceMapper.class)).thenReturn(namespaceMapper);
    }

    @Test
    public void testNullIdsIsRejected() {
        final BatchNamespaceCommonDTO dto = new BatchNamespaceCommonDTO();
        dto.setNamespaceId("default");

        final var violations = validator.validate(dto);

        assertThat(violations.size(), is(1));
        assertThat(violations.iterator().next().getPropertyPath().toString(), is("ids"));
    }

    @Test
    public void testEmptyIdsIsRejected() {
        final BatchNamespaceCommonDTO dto = new BatchNamespaceCommonDTO();
        dto.setNamespaceId("default");
        dto.setIds(Collections.emptyList());

        final var violations = validator.validate(dto);

        assertThat(violations.size(), is(1));
        assertThat(violations.iterator().next().getPropertyPath().toString(), is("ids"));
    }

    @Test
    public void testBlankIdIsRejected() {
        final BatchNamespaceCommonDTO dto = new BatchNamespaceCommonDTO();
        dto.setNamespaceId("default");
        dto.setIds(Arrays.asList("id-1", " "));

        final var violations = validator.validate(dto);

        assertThat(violations.size(), is(1));
        assertThat(violations.iterator().next().getPropertyPath().toString(), is("ids[1].<list element>"));
    }

    @Test
    public void testMissingNamespaceIdIsRejected() {
        final BatchNamespaceCommonDTO dto = new BatchNamespaceCommonDTO();
        dto.setIds(Arrays.asList("id-1", "id-2"));

        final var violations = validator.validate(dto);

        assertThat(violations.iterator().next().getPropertyPath().toString(), is("namespaceId"));
    }

    @Test
    public void testValidBatchHasNoViolations() {
        final BatchNamespaceCommonDTO dto = new BatchNamespaceCommonDTO();
        dto.setNamespaceId("default");
        dto.setIds(Arrays.asList("id-1", "id-2"));

        assertThat(validator.validate(dto), is(empty()));
    }

    @Test
    public void testEqualsAndHashCodeFollowFieldValues() {
        final BatchNamespaceCommonDTO first = new BatchNamespaceCommonDTO();
        first.setNamespaceId("default");
        first.setIds(Arrays.asList("id-1"));
        first.setEnabled(Boolean.TRUE);
        final BatchNamespaceCommonDTO second = new BatchNamespaceCommonDTO();
        second.setNamespaceId("default");
        second.setIds(Arrays.asList("id-1"));
        second.setEnabled(Boolean.TRUE);

        assertThat(first, is(second));
        assertThat(first.hashCode(), is(second.hashCode()));
        assertThat(first.equals("another-type"), is(false));
        assertThat(first.equals(null), is(false));
        second.setEnabled(Boolean.FALSE);
        assertThat(first.equals(second), is(false));
    }
}
