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

import com.google.common.util.concurrent.Striped;

import java.util.concurrent.locks.Lock;

/**
 * Shared striped locks serializing lifecycle operations per Ingress key across reconcilers.
 *
 * <p>Lock ordering: Ingress lock -> {@code IngressReconciler.class} monitor -> repository locks.
 * Callers must hold at most one Ingress lock at a time.</p>
 */
final class IngressLocks {

    private static final int STRIPES = 64;

    private static final Striped<Lock> LOCKS = Striped.lock(STRIPES);

    private IngressLocks() {
    }

    static Lock get(final String namespace, final String ingressName) {
        return LOCKS.get(namespace + "/" + ingressName);
    }
}
