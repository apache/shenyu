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

package org.apache.shenyu.admin.model.vo;

import com.fasterxml.jackson.annotation.JsonRawValue;
import org.apache.shenyu.admin.model.entity.GraphRevisionDO;

/**
 * A graph revision as returned by Admin. The stored definition is embedded as JSON.
 */
public record GraphRevisionVO(String namespaceId, String graphId, long revision, @JsonRawValue String graph) {

    public GraphRevisionVO(final GraphRevisionDO row) {
        this(row.getNamespaceId(), row.getGraphId(), row.getRevision(), row.getGraphJson());
    }
}
