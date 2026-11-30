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
import org.apache.shenyu.admin.service.prompt.PromptEvaluation;
import org.apache.shenyu.admin.service.prompt.PromptRegistryService.Scope;
import org.apache.shenyu.admin.service.prompt.PromptRegistryService;
import org.apache.shiro.authz.annotation.RequiresPermissions;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.http.converter.HttpMessageNotReadableException;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.ResponseStatus;
import org.springframework.web.server.ResponseStatusException;

/**
 * Namespace and tenant are validated lookup selectors. The authenticated caller supplies no trust settings.
 */
@RestApi("/prompt-registry/{namespace}/{tenant}/{prompt}")
public class PromptRegistryController {

    private final PromptRegistryService registry;

    public PromptRegistryController(final PromptRegistryService registry) {
        this.registry = registry;
    }

    /**
     * Save a scoped draft.
     *
     * @param namespace gateway namespace
     * @param tenant authorized tenant
     * @param prompt logical prompt identifier
     * @param draft draft content and expected generation
     * @return the saved draft
     */
    @PutMapping("/draft")
    @RequiresPermissions("plugin:aiPromptRegistry:edit")
    public ShenyuAdminResult draft(@PathVariable("namespace") final String namespace, @PathVariable("tenant") final String tenant, @PathVariable("prompt") final String prompt,
                                   @RequestBody final PromptRegistryService.Draft draft) {
        return ShenyuAdminResult.success(registry.draft(new Scope(namespace, tenant, prompt), draft));
    }

    /**
     * Freeze a validated draft.
     *
     * @param namespace gateway namespace
     * @param tenant authorized tenant
     * @param prompt logical prompt identifier
     * @param freeze version and draft generation
     * @return the immutable manifest
     */
    @PostMapping("/versions")
    @RequiresPermissions("plugin:aiPromptRegistry:edit")
    public ShenyuAdminResult freeze(@PathVariable("namespace") final String namespace, @PathVariable("tenant") final String tenant, @PathVariable("prompt") final String prompt,
                                    @RequestBody final PromptRegistryService.Freeze freeze) {
        return ShenyuAdminResult.success(registry.freeze(new Scope(namespace, tenant, prompt), freeze));
    }

    /**
     * Submit signed evaluator output.
     *
     * @param namespace gateway namespace
     * @param tenant authorized tenant
     * @param prompt logical prompt identifier
     * @param evidence signed aggregate receipt
     * @return the receipt identifier
     */
    @PostMapping("/receipts")
    @RequiresPermissions("plugin:aiPromptRegistry:evaluate")
    public ShenyuAdminResult evidence(@PathVariable("namespace") final String namespace, @PathVariable("tenant") final String tenant, @PathVariable("prompt") final String prompt,
                                      @RequestBody final PromptEvaluation evidence) {
        return ShenyuAdminResult.success("Evaluation receipt", registry.submitEvidence(new Scope(namespace, tenant, prompt), evidence));
    }

    /**
     * Advance a release.
     *
     * @param namespace gateway namespace
     * @param tenant authorized tenant
     * @param prompt logical prompt identifier
     * @param command guarded release transition
     * @return the recorded release outcome
     */
    @PostMapping("/releases")
    @RequiresPermissions("plugin:aiPromptRegistry:publish")
    public ShenyuAdminResult release(@PathVariable("namespace") final String namespace, @PathVariable("tenant") final String tenant, @PathVariable("prompt") final String prompt,
                                     @RequestBody final PromptRegistryService.Command command) {
        return ShenyuAdminResult.success(registry.release(new Scope(namespace, tenant, prompt), command));
    }

    /**
     * Retrieve scoped release data.
     *
     * @param namespace gateway namespace
     * @param tenant authorized tenant
     * @param prompt logical prompt identifier
     * @param kind registry record kind
     * @param item scoped record identifier
     * @return the authorized record
     */
    @GetMapping("/{kind}/{item}")
    @RequiresPermissions("plugin:aiPromptRegistry:read")
    public ShenyuAdminResult read(@PathVariable("namespace") final String namespace, @PathVariable("tenant") final String tenant, @PathVariable("prompt") final String prompt,
                                  @PathVariable("kind") final String kind, @PathVariable("item") final String item) {
        return ShenyuAdminResult.success(registry.read(new Scope(namespace, tenant, prompt), kind, item));
    }

    /**
     * Return a fixed error to keep rejected templates and evaluator payloads out of responses.
     *
     * @return validation error
     */
    @ExceptionHandler({IllegalArgumentException.class, NullPointerException.class,
        HttpMessageNotReadableException.class})
    @ResponseStatus(HttpStatus.BAD_REQUEST)
    public ShenyuAdminResult invalidInput() {
        return ShenyuAdminResult.error("Invalid prompt registry request");
    }

    /**
     * Preserve the distinguishable conflict and absent-record HTTP statuses.
     *
     * @param failure rejected database lookup or transition
     * @return scoped error response
     */
    @ExceptionHandler(ResponseStatusException.class)
    public ResponseEntity<ShenyuAdminResult> rejected(final ResponseStatusException failure) {
        return ResponseEntity.status(failure.getStatusCode()).body(ShenyuAdminResult.error(failure.getReason()));
    }
}
