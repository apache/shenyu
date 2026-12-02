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

package org.apache.shenyu.admin.service.impl;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.MapperFeature;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.json.JsonMapper;
import org.apache.commons.codec.digest.DigestUtils;
import org.apache.shenyu.admin.exception.GraphConflictException;
import org.apache.shenyu.admin.exception.ResourceNotFoundException;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.mapper.GraphPublicationMapper;
import org.apache.shenyu.admin.model.entity.GraphDraftDO;
import org.apache.shenyu.admin.model.entity.GraphRevisionDO;
import org.apache.shenyu.admin.model.vo.GraphDraftVO;
import org.apache.shenyu.admin.model.vo.GraphRevisionVO;
import org.apache.shenyu.admin.service.GraphPublicationService;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.GraphBranchData;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shenyu.common.dto.GraphNodeData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.graph.GraphLimits;
import org.apache.shenyu.common.graph.GraphTopology;
import org.apache.shenyu.common.graph.GraphValidator;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * Stores namespace-scoped drafts and immutable desired revisions. The draft version
 * is a write token shared by edits, publication, rollback and deletion.
 */
@Service
public class GraphPublicationServiceImpl implements GraphPublicationService {

    private static final int NAMESPACE_ID_MAX_LENGTH = 50;

    private static final int GRAPH_ID_MAX_LENGTH = 128;

    private static final ObjectMapper JSON = JsonMapper.builder().enable(MapperFeature.SORT_PROPERTIES_ALPHABETICALLY).build();

    // These standard gateway starters supply plugin beans independently of Admin plugin rows.
    // Binding on each gateway resolves the configured HTTP client and the actual installed beans.
    private static final Set<String> GATEWAY_PLUGIN_NAMES = Set.of(PluginEnum.GLOBAL.getName(), PluginEnum.URI.getName(),
            PluginEnum.NETTY_HTTP_CLIENT.getName(), PluginEnum.WEB_CLIENT.getName(), PluginEnum.RPC_PARAM_TRANSFORM.getName(), PluginEnum.RESPONSE.getName());

    private final GraphPublicationMapper mapper;

    public GraphPublicationServiceImpl(final GraphPublicationMapper mapper) {
        this.mapper = mapper;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public GraphDraftVO createDraft(final String namespaceId, final String graphId, final GraphData graph) {
        GraphDraftDO draft = new GraphDraftDO();
        draft.setNamespaceId(namespaceId);
        draft.setGraphId(graphId);
        draft.setDraftVersion(1);
        draft.setDraftJson(draftJson(namespaceId, graphId, graph));
        try {
            if (mapper.insertDraft(draft) == 0) {
                throw new ResourceNotFoundException("Namespace not found");
            }
        } catch (DuplicateKeyException ex) {
            throw new GraphConflictException("Graph identity already exists", ex);
        }
        return new GraphDraftVO(draft);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public GraphDraftVO updateDraft(final String namespaceId, final String graphId, final long expectedDraftVersion, final GraphData graph) {
        GraphDraftDO draft = forWrite(namespaceId, graphId, expectedDraftVersion);
        draft.setDraftJson(draftJson(namespaceId, graphId, graph));
        save(draft, expectedDraftVersion, draft.getPublishedRevision());
        return new GraphDraftVO(draft);
    }

    @Override
    public GraphDraftVO getDraft(final String namespaceId, final String graphId) {
        return new GraphDraftVO(requireDraft(namespaceId, graphId));
    }

    private GraphDraftDO requireDraft(final String namespaceId, final String graphId) {
        requireIdentity(namespaceId, NAMESPACE_ID_MAX_LENGTH);
        requireIdentity(graphId, GRAPH_ID_MAX_LENGTH);
        GraphDraftDO head = mapper.findDraft(namespaceId, graphId);
        if (Objects.isNull(head)) {
            throw new ResourceNotFoundException("Graph not found");
        }
        return head;
    }

    @Override
    public List<String> validateDraft(final String namespaceId, final String graphId) {
        GraphDraftDO draft = requireDraft(namespaceId, graphId);
        requireLive(draft);
        return validate(decode(draft.getDraftJson()));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public GraphRevisionVO publish(final String namespaceId, final String graphId, final long expectedDraftVersion) {
        GraphDraftDO draft = forWrite(namespaceId, graphId, expectedDraftVersion);
        requireLive(draft);
        return append(draft, decode(draft.getDraftJson()));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public GraphRevisionVO rollback(final String namespaceId, final String graphId, final long expectedDraftVersion, final long sourceRevision) {
        GraphDraftDO draft = forWrite(namespaceId, graphId, expectedDraftVersion);
        GraphRevisionDO source = requireRevision(namespaceId, graphId, sourceRevision);
        if (Objects.isNull(source.getGraphJson())) {
            throw new ValidFailException("Cannot restore a deletion revision");
        }
        GraphData graph = decode(source.getGraphJson());
        if (Objects.isNull(draft.getDraftJson())) {
            draft.setDraftJson(draftJson(namespaceId, graphId, graph));
        }
        return append(draft, graph);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public GraphRevisionVO delete(final String namespaceId, final String graphId, final long expectedDraftVersion) {
        GraphDraftDO draft = forWrite(namespaceId, graphId, expectedDraftVersion);
        requireLive(draft);
        draft.setDraftJson(null);
        return append(draft, null);
    }

    @Override
    public GraphRevisionVO getRevision(final String namespaceId, final String graphId, final long revision) {
        return new GraphRevisionVO(requireRevision(namespaceId, graphId, revision));
    }

    private GraphRevisionDO requireRevision(final String namespaceId, final String graphId, final long revision) {
        requireIdentity(namespaceId, NAMESPACE_ID_MAX_LENGTH);
        requireIdentity(graphId, GRAPH_ID_MAX_LENGTH);
        GraphRevisionDO result = mapper.findRevision(namespaceId, graphId, revision);
        if (Objects.isNull(result)) {
            throw new ResourceNotFoundException("Graph revision not found");
        }
        return result;
    }

    @Override
    public List<GraphRevisionVO> history(final String namespaceId, final String graphId) {
        requireDraft(namespaceId, graphId);
        return mapper.listRevisions(namespaceId, graphId).stream().map(GraphRevisionVO::new).toList();
    }

    @Override
    public List<GraphRevisionVO> snapshot(final String namespaceId) {
        requireIdentity(namespaceId, NAMESPACE_ID_MAX_LENGTH);
        return mapper.listPublished(namespaceId).stream().map(GraphRevisionVO::new).toList();
    }

    private String draftJson(final String namespaceId, final String graphId, final GraphData graph) {
        requireIdentity(namespaceId, NAMESPACE_ID_MAX_LENGTH);
        requireIdentity(graphId, GRAPH_ID_MAX_LENGTH);
        if (Objects.isNull(graph) || !namespaceId.equals(graph.getNamespaceId()) || !graphId.equals(graph.getGraphId())) {
            throw new ValidFailException("Graph identity must match the namespace and graph in the request path");
        }
        if (Objects.nonNull(graph.getDeploymentBinding()) && graph.getDeploymentBinding().isBlank()) {
            throw new ValidFailException("Deployment binding must be an identity or null for namespace scope");
        }
        GraphData editable = JSON.convertValue(graph, GraphData.class);
        editable.setRevision(0);
        editable.setContentHash(null);
        return encode(editable);
    }

    private void requireIdentity(final String value, final int maxLength) {
        if (GraphTopology.isBlank(value) || value.length() > maxLength || !value.equals(value.strip())) {
            throw new ValidFailException("Invalid graph or namespace identity");
        }
    }

    private GraphDraftDO forWrite(final String namespaceId, final String graphId, final long expectedVersion) {
        GraphDraftDO draft = requireDraft(namespaceId, graphId);
        if (draft.getDraftVersion() != expectedVersion) {
            throw conflict();
        }
        return draft;
    }

    private void requireLive(final GraphDraftDO draft) {
        if (Objects.isNull(draft.getDraftJson())) {
            throw new GraphConflictException("Graph has been deleted");
        }
    }

    private GraphRevisionVO append(final GraphDraftDO draft, final GraphData graph) {
        long previousRevision = draft.getPublishedRevision();
        GraphRevisionDO revision = new GraphRevisionDO();
        revision.setNamespaceId(draft.getNamespaceId());
        revision.setGraphId(draft.getGraphId());
        revision.setRevision(Math.incrementExact(previousRevision));
        if (Objects.nonNull(graph)) {
            List<String> errors = validate(graph);
            if (!errors.isEmpty()) {
                throw new ValidFailException(String.join("; ", errors));
            }
            // Node order is immaterial. CHOICE branch order must be preserved.
            graph.getNodes().sort(Comparator.comparing(GraphNodeData::getNodeId));
            graph.setRevision(0);
            graph.setContentHash(null);
            graph.setContentHash(DigestUtils.sha256Hex(encode(graph)));
            graph.setRevision(revision.getRevision());
            revision.setGraphJson(encode(graph));
        }
        draft.setPublishedRevision(revision.getRevision());
        save(draft, draft.getDraftVersion(), previousRevision);
        if (mapper.insertRevision(revision) != 1) {
            throw new IllegalStateException("Could not insert graph revision");
        }
        return new GraphRevisionVO(revision);
    }

    private void save(final GraphDraftDO draft, final long expectedVersion, final long previousRevision) {
        draft.setDraftVersion(Math.incrementExact(expectedVersion));
        if (mapper.updateDraft(draft, expectedVersion, previousRevision) != 1) {
            throw conflict();
        }
    }

    private GraphConflictException conflict() {
        return new GraphConflictException("Graph changed; reload the draft version");
    }

    private List<String> validate(final GraphData graph) {
        List<String> inputErrors = checkTraversalInput(graph);
        if (!inputErrors.isEmpty()) {
            return inputErrors;
        }
        // An editable draft may omit its entry. The traversal queue accepts a blank ID but cannot enqueue null.
        if (Objects.isNull(graph.getEntryNodeId())) {
            graph.setEntryNodeId("");
        }
        Set<String> plugins = new HashSet<>(GATEWAY_PLUGIN_NAMES);
        for (PluginData configured : mapper.listConfiguredPlugins(graph.getNamespaceId())) {
            if (Boolean.TRUE.equals(configured.getEnabled())) {
                plugins.add(configured.getName());
            } else {
                plugins.remove(configured.getName());
            }
        }
        GraphValidator validator = new GraphValidator(plugins);
        List<String> errors = new ArrayList<>(validator.validate(graph));
        if (Objects.nonNull(graph.getNodes())) {
            graph.getNodes().stream().filter(GraphTopology::isChoice).forEach(node -> validateConditions(node, errors));
        }
        return errors;
    }

    private List<String> checkTraversalInput(final GraphData graph) {
        List<GraphNodeData> nodes = graph.getNodes();
        if (Objects.isNull(nodes)) {
            return List.of();
        }
        GraphLimits limits = GraphLimits.defaults();
        if (nodes.size() > limits.getMaxNodes()) {
            return List.of("graph '" + graph.getGraphId() + "' has " + nodes.size() + " nodes, exceeding max " + limits.getMaxNodes());
        }
        // Only a branching graph can reach an unfinished leaf through many paths. The shared walker counts paths at END.
        Set<String> indexed = new HashSet<>();
        boolean branching = false;
        String unfinishedLeaf = null;
        for (GraphNodeData node : nodes) {
            if (GraphTopology.isChoice(node) && Objects.nonNull(node.getConditions()) && node.getConditions().size() > limits.getMaxOutDegree()) {
                return List.of("CHOICE node '" + node.getNodeId() + "' has " + node.getConditions().size() + " branches, exceeding max out-degree " + limits.getMaxOutDegree());
            }
            // GraphValidator traverses only the first node with each nonblank ID.
            if (Objects.isNull(node) || GraphTopology.isBlank(node.getNodeId()) || !indexed.add(node.getNodeId())) {
                continue;
            }
            List<String> successors = GraphTopology.successorsOf(node);
            branching |= successors.size() > 1;
            if (Objects.isNull(unfinishedLeaf) && successors.isEmpty() && !GraphTopology.isEnd(node)) {
                unfinishedLeaf = node.getNodeId();
            }
        }
        if (branching && Objects.nonNull(unfinishedLeaf)) {
            return List.of("node '" + unfinishedLeaf + "' has no successor. A path must terminate at an END node");
        }
        return List.of();
    }

    private void validateConditions(final GraphNodeData node, final List<String> errors) {
        if (Objects.isNull(node.getConditions())) {
            return;
        }
        for (GraphBranchData branch : node.getConditions()) {
            if (Objects.isNull(branch)) {
                continue;
            }
            if (!MatchModeEnum.match(branch.getMatchMode(), MatchModeEnum.AND) && !MatchModeEnum.match(branch.getMatchMode(), MatchModeEnum.OR)) {
                errors.add("Invalid match mode at CHOICE node " + node.getNodeId());
            }
            if (Objects.isNull(branch.getConditions()) || branch.getConditions().stream().anyMatch(this::invalidCondition)) {
                errors.add("Invalid conditions at CHOICE node " + node.getNodeId());
            }
        }
    }

    private boolean invalidCondition(final ConditionData condition) {
        return Objects.isNull(condition) || GraphTopology.isBlank(condition.getParamType()) || GraphTopology.isBlank(condition.getOperator());
    }

    private String encode(final GraphData graph) {
        try {
            return JSON.writeValueAsString(graph);
        } catch (JsonProcessingException ex) {
            throw new IllegalStateException("Cannot serialize graph", ex);
        }
    }

    private GraphData decode(final String json) {
        try {
            return JSON.readValue(json, GraphData.class);
        } catch (JsonProcessingException ex) {
            throw new IllegalStateException("Cannot read stored graph", ex);
        }
    }
}
