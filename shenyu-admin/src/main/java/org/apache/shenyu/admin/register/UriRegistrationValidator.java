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

package org.apache.shenyu.admin.register;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;

/**
 * Validates URI registration data received by Admin.
 */
public final class UriRegistrationValidator {

    private UriRegistrationValidator() {
    }

    /**
     * Check the routing fields required to dispatch a queued registration and its optional probe.
     *
     * @param registration queued URI registration
     * @return whether the record can be dispatched to its subscriber
     */
    public static boolean isValidForDispatch(final URIRegisterDTO registration) {
        return StringUtils.isNoneBlank(registration.getContextPath(), registration.getRpcType(), registration.getNamespaceId())
                && hasValidReadinessProbe(registration);
    }

    /**
     * Check the optional readiness declaration using the same rules that encode it for discovery.
     *
     * @param registration URI registration
     * @return whether the probe is absent or supported
     */
    public static boolean hasValidReadinessProbe(final URIRegisterDTO registration) {
        try {
            ReadinessProbePolicy.descriptor(registration.getReadinessProbe());
            return true;
        } catch (IllegalArgumentException invalidDescriptor) {
            return false;
        }
    }
}
