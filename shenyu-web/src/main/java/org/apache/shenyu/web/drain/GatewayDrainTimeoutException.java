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

package org.apache.shenyu.web.drain;

/**
 * Signal raised when the gateway drain deadline expires for an active request or stream.
 */
public final class GatewayDrainTimeoutException extends RuntimeException {

    private static final long serialVersionUID = 1L;

    /**
     * Create a drain timeout exception without stack trace capture.
     *
     * @param message failure description
     */
    public GatewayDrainTimeoutException(final String message) {
        super(message, null, false, false);
    }
}
