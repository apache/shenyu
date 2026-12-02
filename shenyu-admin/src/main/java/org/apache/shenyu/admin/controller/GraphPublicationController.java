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
import org.apache.shenyu.admin.exception.GraphConflictException;
import org.apache.shenyu.admin.exception.ResourceNotFoundException;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.service.GraphAccessService;
import org.apache.shenyu.admin.service.GraphPublicationService;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shiro.SecurityUtils;
import org.apache.shiro.authz.AuthorizationException;
import org.apache.shiro.authz.UnauthenticatedException;
import org.apache.shiro.authz.annotation.RequiresPermissions;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.http.converter.HttpMessageNotReadableException;
import org.springframework.web.bind.MissingServletRequestParameterException;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.method.annotation.MethodArgumentTypeMismatchException;

/**
 * Manages graph drafts and published desired state within one namespace.
 */
@RestApi("/graph/{namespaceId}")
public class GraphPublicationController {

    private final GraphPublicationService graphs;

    private final GraphAccessService access;

    public GraphPublicationController(final GraphPublicationService graphs, final GraphAccessService access) {
        this.graphs = graphs;
        this.access = access;
    }

    /**
     * Create a graph draft.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param graph editable definition
     * @return the operation result
     */
    @PostMapping("/{graphId}/draft")
    @RequiresPermissions(GraphAccessService.EDIT)
    public ShenyuAdminResult createDraft(@PathVariable("namespaceId") final String namespaceId,
                                         @PathVariable("graphId") final String graphId,
                                         @RequestBody final GraphData graph) {
        return ShenyuAdminResult.success(access.write(namespaceId, () -> graphs.createDraft(namespaceId, graphId, graph)));
    }

    /**
     * Read the current draft and its edit version.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @return the operation result
     */
    @GetMapping("/{graphId}/draft")
    public ShenyuAdminResult getDraft(@PathVariable("namespaceId") final String namespaceId,
                                      @PathVariable("graphId") final String graphId) {
        return ShenyuAdminResult.success(access.read(namespaceId, () -> graphs.getDraft(namespaceId, graphId)));
    }

    /**
     * Replace a draft at the expected edit version.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param expectedDraftVersion last observed draft version
     * @param graph editable definition
     * @return the operation result
     */
    @PutMapping("/{graphId}/draft")
    @RequiresPermissions(GraphAccessService.EDIT)
    public ShenyuAdminResult updateDraft(@PathVariable("namespaceId") final String namespaceId,
                                         @PathVariable("graphId") final String graphId,
                                         @RequestParam("expectedDraftVersion") final long expectedDraftVersion,
                                         @RequestBody final GraphData graph) {
        return ShenyuAdminResult.success(access.write(namespaceId, () -> graphs.updateDraft(namespaceId, graphId, expectedDraftVersion, graph)));
    }

    /**
     * Check a saved draft against publication rules.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @return the operation result
     */
    @PostMapping("/{graphId}/validate")
    public ShenyuAdminResult validateDraft(@PathVariable("namespaceId") final String namespaceId,
                                           @PathVariable("graphId") final String graphId) {
        return ShenyuAdminResult.success(access.read(namespaceId, () -> graphs.validateDraft(namespaceId, graphId)));
    }

    /**
     * Validate and publish the selected draft version.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param expectedDraftVersion last observed draft version
     * @return the operation result
     */
    @PostMapping("/{graphId}/publish")
    @RequiresPermissions(GraphAccessService.EDIT)
    public ShenyuAdminResult publish(@PathVariable("namespaceId") final String namespaceId,
                                     @PathVariable("graphId") final String graphId,
                                     @RequestParam("expectedDraftVersion") final long expectedDraftVersion) {
        return ShenyuAdminResult.success(access.write(namespaceId, () -> graphs.publish(namespaceId, graphId, expectedDraftVersion)));
    }

    /**
     * List immutable graph revisions.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @return the operation result
     */
    @GetMapping("/{graphId}/revisions")
    public ShenyuAdminResult history(@PathVariable("namespaceId") final String namespaceId,
                                     @PathVariable("graphId") final String graphId) {
        return ShenyuAdminResult.success(access.read(namespaceId, () -> graphs.history(namespaceId, graphId)));
    }

    /**
     * Read an immutable graph revision.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param revision historical revision number
     * @return the operation result
     */
    @GetMapping("/{graphId}/revisions/{revision}")
    public ShenyuAdminResult getRevision(@PathVariable("namespaceId") final String namespaceId,
                                         @PathVariable("graphId") final String graphId,
                                         @PathVariable("revision") final long revision) {
        return ShenyuAdminResult.success(access.read(namespaceId, () -> graphs.getRevision(namespaceId, graphId, revision)));
    }

    /**
     * Republish historical content under a new revision.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param expectedDraftVersion last observed draft version
     * @param revision historical revision number
     * @return the operation result
     */
    @PostMapping("/{graphId}/revisions/{revision}/rollback")
    @RequiresPermissions(GraphAccessService.EDIT)
    public ShenyuAdminResult rollback(@PathVariable("namespaceId") final String namespaceId,
                                      @PathVariable("graphId") final String graphId,
                                      @RequestParam("expectedDraftVersion") final long expectedDraftVersion,
                                      @PathVariable("revision") final long revision) {
        return ShenyuAdminResult.success(access.write(namespaceId, () -> graphs.rollback(namespaceId, graphId, expectedDraftVersion, revision)));
    }

    /**
     * Publish a graph deletion.
     *
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param expectedDraftVersion last observed draft version
     * @return the operation result
     */
    @DeleteMapping("/{graphId}")
    @RequiresPermissions(GraphAccessService.EDIT)
    public ShenyuAdminResult delete(@PathVariable("namespaceId") final String namespaceId,
                                    @PathVariable("graphId") final String graphId,
                                    @RequestParam("expectedDraftVersion") final long expectedDraftVersion) {
        return ShenyuAdminResult.success(access.write(namespaceId, () -> graphs.delete(namespaceId, graphId, expectedDraftVersion)));
    }

    /**
     * Read committed desired state for namespace reconciliation.
     *
     * @param namespaceId target namespace
     * @return the operation result
     */
    @GetMapping("/snapshot")
    public ShenyuAdminResult snapshot(@PathVariable("namespaceId") final String namespaceId) {
        return ShenyuAdminResult.success(access.read(namespaceId, () -> graphs.snapshot(namespaceId)));
    }

    @ExceptionHandler(UnauthenticatedException.class)
    ResponseEntity<ShenyuAdminResult> handleUnauthenticated(final UnauthenticatedException exception) {
        return ResponseEntity.status(HttpStatus.UNAUTHORIZED).body(ShenyuAdminResult.error(HttpStatus.UNAUTHORIZED.value(), exception.getMessage()));
    }

    @ExceptionHandler(AuthorizationException.class)
    ResponseEntity<ShenyuAdminResult> handlePermissionDenied() {
        HttpStatus status = SecurityUtils.getSubject().isAuthenticated() ? HttpStatus.FORBIDDEN : HttpStatus.UNAUTHORIZED;
        return ResponseEntity.status(status).body(ShenyuAdminResult.error(status.value(), "Graph access denied"));
    }

    @ExceptionHandler(ValidFailException.class)
    ResponseEntity<ShenyuAdminResult> handleInvalidGraph(final ValidFailException exception) {
        return graphError(HttpStatus.BAD_REQUEST, exception.getMessage());
    }

    @ExceptionHandler(ResourceNotFoundException.class)
    ResponseEntity<ShenyuAdminResult> handleMissingGraph(final ResourceNotFoundException exception) {
        return graphError(HttpStatus.NOT_FOUND, exception.getMessage());
    }

    @ExceptionHandler(GraphConflictException.class)
    ResponseEntity<ShenyuAdminResult> handleGraphConflict(final GraphConflictException exception) {
        return graphError(HttpStatus.CONFLICT, exception.getMessage());
    }

    private ResponseEntity<ShenyuAdminResult> graphError(final HttpStatus status, final String message) {
        return ResponseEntity.status(status).body(ShenyuAdminResult.error(status.value(), message));
    }

    @ExceptionHandler({HttpMessageNotReadableException.class, MissingServletRequestParameterException.class, MethodArgumentTypeMismatchException.class})
    ResponseEntity<ShenyuAdminResult> handleInvalidRequest() {
        return ResponseEntity.badRequest().body(ShenyuAdminResult.error(HttpStatus.BAD_REQUEST.value(), "Invalid graph request body or parameter"));
    }
}
