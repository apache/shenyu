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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.aspect.annotation.RestApi;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.service.revision.NamespaceRevisionService;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestParam;

/** Admin operations for staging and assigning complete Rewrite revisions. */
@RestApi("/namespace-revision/{namespaceId}")
public class NamespaceRevisionController {

    private final NamespaceRevisionService service;

    public NamespaceRevisionController(final NamespaceRevisionService service) {
        this.service = service;
    }

    /**
     * Get the current published head.
     * @param namespaceId namespace
     * @return enrollment and revision
     */
    @GetMapping("/status")
    public ShenyuAdminResult status(@PathVariable final String namespaceId) {
        return ShenyuAdminResult.success("", service.status(namespaceId));
    }

    /**
     * Start collecting draft changes for a namespace.
     * @param namespaceId namespace
     * @return latest publication
     */
    @PostMapping("/enroll")
    public ShenyuAdminResult enroll(@PathVariable final String namespaceId) {
        return ShenyuAdminResult.success("", service.enroll(namespaceId));
    }

    /**
     * Publish the current draft or restore a retained publication as a higher revision.
     * @param namespaceId namespace
     * @param baseRevision expected head
     * @param restoreRevision optional rollback source
     * @return new immutable publication
     */
    @PostMapping("/publish")
    public ShenyuAdminResult publish(@PathVariable final String namespaceId, @RequestParam final long baseRevision,
                                     @RequestParam(required = false) final Long restoreRevision) {
        return ShenyuAdminResult.success("", service.publish(namespaceId, baseRevision, restoreRevision));
    }

    /**
     * Move a configured gateway to a retained publication.
     * @param namespaceId namespace
     * @param targetId gateway identity
     * @param baseRevision expected assignment
     * @param revision desired assignment
     * @return effective assignment
     */
    @PutMapping("/targets/{targetId}")
    public ShenyuAdminResult assign(@PathVariable final String namespaceId, @PathVariable final String targetId,
                                    @RequestParam final long baseRevision, @RequestParam final long revision) {
        return ShenyuAdminResult.success("", service.assign(namespaceId, targetId, baseRevision, revision));
    }
}
