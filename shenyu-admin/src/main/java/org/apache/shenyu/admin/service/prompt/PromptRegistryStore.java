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

package org.apache.shenyu.admin.service.prompt;

import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.utils.GsonUtils;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.http.HttpStatus;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.core.support.SqlCharacterValue;
import org.springframework.stereotype.Repository;
import org.springframework.web.server.ResponseStatusException;

import java.io.StringReader;
import java.util.List;
import java.util.Objects;

/** Database owner for immutable entries and compare-and-set draft and release updates. */
@Repository
public class PromptRegistryStore {

    private final JdbcTemplate jdbc;

    public PromptRegistryStore(final JdbcTemplate jdbc) {
        this.jdbc = jdbc;
    }

    /**
     * Load a database entry by opaque primary key.
     *
     * @param key scope-qualified database key
     * @return the matching record, or null
     */
    public Entry find(final Key key) {
        List<Entry> rows = jdbc.query("SELECT generation, content FROM ai_prompt_registry WHERE record_key = ?",
                (rs, index) -> new Entry(rs.getLong(1), rs.getString(2)), key.storageKey());
        return rows.isEmpty() ? null : rows.get(0);
    }

    /**
     * Require an existing entry within the already authorized scope.
     *
     * @param key scope-qualified database key
     * @return the stored record
     */
    public Entry get(final Key key) {
        Entry entry = find(key);
        if (Objects.isNull(entry)) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, "Prompt registry record unavailable");
        }
        return entry;
    }

    /**
     * Claim a previously unused key.
     *
     * @param key scope-qualified database key
     * @param generation database record generation
     * @param value registry content
     */
    public void insert(final Key key, final long generation, final Object value) {
        try {
            jdbc.update("INSERT INTO ai_prompt_registry(record_key, record_kind, generation, content) VALUES (?, ?, ?, ?)",
                    key.storageKey(), key.kind(), generation, content(value));
        } catch (DuplicateKeyException ex) {
            throw conflict();
        }
    }

    /**
     * Replace just a draft or complete namespace snapshot guarded by its current generation.
     *
     * @param key scope-qualified database key
     * @param expected expected current record generation
     * @param value registry content
     */
    public void replace(final Key key, final long expected, final Object value) {
        PromptManifest.require(List.of("draft", "snapshot", "tip").contains(key.kind()));
        if (expected == 0) {
            insert(key, 1, value);
        } else if (jdbc.update("UPDATE ai_prompt_registry SET generation = ?, content = ? WHERE record_key = ? AND generation = ?",
                expected + 1, content(value), key.storageKey(), expected) != 1) {
            throw conflict();
        }
    }

    private static SqlCharacterValue content(final Object value) {
        String json = GsonUtils.getGson().toJson(value);
        return new SqlCharacterValue(new StringReader(json), json.length());
    }

    /**
     * An immutable key exists or a compare-and-set generation has changed.
     *
     * @return a revision conflict response
     */
    public static ResponseStatusException conflict() {
        return new ResponseStatusException(HttpStatus.CONFLICT, "Prompt registry revision conflict");
    }

    /** Row key includes its namespace and tenant before hashing. */
    public record Key(String kind, String namespace, String tenant, String prompt, String item) {
        String storageKey() {
            return PromptManifest.sha256(GsonUtils.getGson().toJson(this));
        }
    }

    /** Read one record and its exact generation. */
    public record Entry(long generation, String content) {
        /**
         * Deserialize previously validated content.
         *
         * @param <T> stored value type
         * @param type requested registry type
         * @return typed registry content
         */
        public <T> T as(final Class<T> type) {
            return GsonUtils.getGson().fromJson(content, type);
        }
    }

}
