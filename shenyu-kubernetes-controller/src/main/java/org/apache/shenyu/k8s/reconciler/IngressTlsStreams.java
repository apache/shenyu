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

package org.apache.shenyu.k8s.reconciler;

import java.io.IOException;
import java.io.InputStream;

/**
 * Reads the stream pair of a Kubernetes TLS entry.
 *
 * <p>The Ingress parsers create one input-stream pair for a TLS entry and reuse it for every host
 * in that entry, so each read must rewind a re-readable stream before consuming it.</p>
 */
final class IngressTlsStreams {

    private IngressTlsStreams() {
    }

    static byte[] read(final InputStream input) throws IOException {
        if (input.markSupported()) {
            input.reset();
        }
        return input.readAllBytes();
    }
}
