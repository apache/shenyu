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

package org.apache.shenyu.admin.config.properties;

import org.apache.shenyu.common.constant.Constants;
import jakarta.annotation.PostConstruct;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

/**
 * Default Divide rule settings used when automatic client registration creates a rule.
 */
@Component
@ConfigurationProperties(prefix = "shenyu.register.divide")
public class DivideRegistrationProperties {

    private static final int DEFAULT_RETRY = 3;

    private static final long DEFAULT_TIMEOUT_MILLIS = Constants.TIME_OUT;

    private int retry = DEFAULT_RETRY;

    private long timeout = DEFAULT_TIMEOUT_MILLIS;

    @PostConstruct
    private void init() {
        validate();
    }

    /**
     * Gets the default HTTP retry count for newly registered Divide rules.
     *
     * @return the default retry count
     */
    public int getRetry() {
        return retry;
    }

    /**
     * Sets the default HTTP retry count for newly registered Divide rules.
     *
     * @param retry the non-negative retry count
     */
    public void setRetry(final int retry) {
        this.retry = retry;
        validate();
    }

    /**
     * Gets the default timeout in milliseconds for newly registered Divide rules.
     *
     * @return the default timeout in milliseconds
     */
    public long getTimeout() {
        return timeout;
    }

    /**
     * Sets the default timeout in milliseconds for newly registered Divide rules.
     *
     * @param timeout the positive timeout in milliseconds
     */
    public void setTimeout(final long timeout) {
        this.timeout = timeout;
        validate();
    }

    private void validate() {
        if (retry < 0) {
            throw new IllegalArgumentException("shenyu.register.divide.retry must not be negative");
        }
        if (timeout <= 0) {
            throw new IllegalArgumentException("shenyu.register.divide.timeout must be greater than zero");
        }
    }
}
