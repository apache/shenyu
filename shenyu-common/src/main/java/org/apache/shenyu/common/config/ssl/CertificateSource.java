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

import java.io.IOException;

/**
 * A managed source of certificate material for one host pattern.
 *
 * <p>A source is read on demand; it owns no scheduling and must not cache the material it returns,
 * so a caller can decide when a replacement is attempted and can compare revisions.</p>
 */
public interface CertificateSource {

    /**
     * The stable identifier of this source, used in diagnostics without exposing key material.
     *
     * @return the source identifier
     */
    String id();

    /**
     * Read the current material from this source.
     *
     * @return the material read from the source
     * @throws IOException when the source cannot be read
     */
    CertificateMaterial load() throws IOException;
}
