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

package org.apache.shenyu.plugin.base.concurrency;

import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.springframework.http.HttpStatus;

import java.util.Objects;

/**
 * Lightweight internal signal raised when adaptive upstream concurrency control rejects an attempt.
 *
 * <p>Extends {@link ShenyuLocalRejectException} so retries and circuit breakers explicitly ignore
 * this signal and local load shedding never amplifies retries or trips upstream circuit breakers.</p>
 */
public final class AdaptiveConcurrencyRejectedException extends ShenyuLocalRejectException {

    private static final long serialVersionUID = 1L;

    private final String ruleKey;

    /**
     * Instantiates a new rejection signal.
     *
     * @param ruleKey the rule key that rejected the attempt
     * @param statusCode the configured HTTP overload status code (503 or 429)
     */
    public AdaptiveConcurrencyRejectedException(final String ruleKey, final int statusCode) {
        super(resolveStatus(statusCode), "Upstream adaptive concurrency limit exceeded for rule: " + ruleKey);
        this.ruleKey = ruleKey;
    }

    /**
     * Gets the rejecting rule key.
     *
     * @return rule key
     */
    public String getRuleKey() {
        return ruleKey;
    }

    @Override
    public Throwable fillInStackTrace() {
        return this;
    }

    private static HttpStatus resolveStatus(final int statusCode) {
        HttpStatus resolved = HttpStatus.resolve(statusCode);
        return Objects.nonNull(resolved) ? resolved : HttpStatus.SERVICE_UNAVAILABLE;
    }
}
