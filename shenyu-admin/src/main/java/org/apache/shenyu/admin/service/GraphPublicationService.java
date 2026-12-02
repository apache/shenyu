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

package org.apache.shenyu.admin.service;

import org.apache.shenyu.admin.model.vo.GraphDraftVO;
import org.apache.shenyu.admin.model.vo.GraphRevisionVO;
import org.apache.shenyu.common.dto.GraphData;

import java.util.List;

/**
 * Manages graph drafts and committed publication history within a namespace.
 */
public interface GraphPublicationService {

    /**
     * Create an unpublished draft at version one.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param graph editable graph
     * @return saved draft
     */
    GraphDraftVO createDraft(String namespaceId, String graphId, GraphData graph);

    /**
     * Create or replace the editable body at an existing head, retaining its current publication.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param expectedDraftVersion write token
     * @param graph editable graph
     * @return updated draft
     */
    GraphDraftVO updateDraft(String namespaceId, String graphId, long expectedDraftVersion, GraphData graph);

    /**
     * Read a graph head, including the write token of a deleted graph.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @return current head
     */
    GraphDraftVO getDraft(String namespaceId, String graphId);

    /**
     * Check the current draft against the namespace plugin catalog.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @return validation errors
     */
    List<String> validateDraft(String namespaceId, String graphId);

    /**
     * Publish the saved draft as a new revision in the same transaction as its desired-state pointer.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param expectedDraftVersion write token
     * @return committed desired revision
     */
    GraphRevisionVO publish(String namespaceId, String graphId, long expectedDraftVersion);

    /**
     * Republish historical content after revalidation. Live drafts retain their independent edits.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param expectedDraftVersion write token
     * @param sourceRevision historical revision to restore
     * @return new desired revision
     */
    GraphRevisionVO rollback(String namespaceId, String graphId, long expectedDraftVersion, long sourceRevision);

    /**
     * Append a deletion tombstone and remove the editable body.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param expectedDraftVersion write token
     * @return new desired tombstone
     */
    GraphRevisionVO delete(String namespaceId, String graphId, long expectedDraftVersion);

    /**
     * Read a published revision or tombstone.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @param revision revision number
     * @return immutable revision
     */
    GraphRevisionVO getRevision(String namespaceId, String graphId, long revision);

    /**
     * Read the ordered history of one graph.
     *
     * @param namespaceId namespace identity
     * @param graphId graph identity
     * @return published revisions
     */
    List<GraphRevisionVO> history(String namespaceId, String graphId);

    /**
     * Read the latest desired revision of each published graph, including deletion tombstones.
     *
     * @param namespaceId namespace identity
     * @return desired revisions for reconciliation
     */
    List<GraphRevisionVO> snapshot(String namespaceId);
}
