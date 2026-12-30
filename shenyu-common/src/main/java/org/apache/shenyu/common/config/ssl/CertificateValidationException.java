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

package org.apache.shenyu.common.config.ssl;

import org.apache.shenyu.common.exception.ShenyuException;

/**
 * Signals that certificate material cannot be used for new TLS handshakes.
 *
 * <p>The message states the failed check only; it never contains the private key, the certificate
 * bytes or a decoder exception that could echo them.</p>
 */
public class CertificateValidationException extends ShenyuException {

    /**
     * Instantiates a new certificate validation exception.
     *
     * @param message the failed check
     */
    public CertificateValidationException(final String message) {
        super(message);
    }

    /**
     * Instantiates a new certificate validation exception.
     *
     * @param message the failed check
     * @param cause the underlying failure, retained for local diagnosis only
     */
    public CertificateValidationException(final String message, final Throwable cause) {
        super(message, cause);
    }
}
