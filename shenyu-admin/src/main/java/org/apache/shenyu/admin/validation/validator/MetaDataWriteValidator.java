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

package org.apache.shenyu.admin.validation.validator;

import org.apache.shenyu.admin.mapper.NamespaceMapper;
import org.apache.shenyu.admin.model.dto.MetaDataDTO;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.validation.annotation.ValidMetaDataWrite;

import jakarta.validation.ConstraintValidator;
import jakarta.validation.ConstraintValidatorContext;
import java.util.Objects;

/**
 * Updates must be authorized against the stored namespace before checking the requested namespace.
 */
public final class MetaDataWriteValidator implements ConstraintValidator<ValidMetaDataWrite, MetaDataDTO> {

    @Override
    public boolean isValid(final MetaDataDTO dto, final ConstraintValidatorContext context) {
        if (Objects.isNull(dto)) {
            return true;
        }
        final String id = dto.getId();
        if (Objects.nonNull(id)) {
            // Keep the previous trim check and reject whitespace that the service treats as a create.
            return !id.trim().isBlank() || reject(context, "id", "id must not be blank");
        }
        final NamespaceMapper namespaceMapper = SpringBeanUtils.getInstance().getBean(NamespaceMapper.class);
        return Boolean.TRUE.equals(namespaceMapper.existed(dto.getNamespaceId()))
                || reject(context, "namespaceId", context.getDefaultConstraintMessageTemplate());
    }

    private boolean reject(final ConstraintValidatorContext context, final String field, final String message) {
        context.disableDefaultConstraintViolation();
        context.buildConstraintViolationWithTemplate(message).addPropertyNode(field).addConstraintViolation();
        return false;
    }
}
