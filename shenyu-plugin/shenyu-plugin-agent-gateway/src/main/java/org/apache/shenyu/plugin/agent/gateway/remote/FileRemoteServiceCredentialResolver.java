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

package org.apache.shenyu.plugin.agent.gateway.remote;

import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget;
import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget.Capability;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.apache.shenyu.plugin.base.credential.MountedOutboundCredentialProvider;

import java.nio.file.Path;

/** Versioned, operator-mounted credential files with independent target binding. */
public final class FileRemoteServiceCredentialResolver implements RemoteServiceCredentialResolver {

    private final MountedOutboundCredentialProvider source;

    /**
     * Create a resolver for the existing managed MCP document format.
     * @param directory trusted directory
     */
    public FileRemoteServiceCredentialResolver(final Path directory) {
        source = new MountedOutboundCredentialProvider(directory);
    }

    @Override
    public RemoteServerBinding.Credential resolve(final RemoteServerBinding.Config target) {
        try {
            OutboundCredentialTarget binding = new OutboundCredentialTarget(Capability.MCP_BEARER, "", target.name(), target.endpoint(),
                    target.credentialRef(), target.credentialVersion());
            try (PreparedOutboundCredential prepared = source.prepare(binding); PreparedOutboundCredential.Lease lease = prepared.acquire(binding)) {
                return lease.apply(value -> new RemoteServerBinding.Credential(target, value));
            }
        } catch (RuntimeException error) {
            throw new SecurityException("Service credential resolution failed");
        }
    }
}
