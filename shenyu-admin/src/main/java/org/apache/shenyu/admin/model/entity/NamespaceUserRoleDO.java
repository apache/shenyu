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


package org.apache.shenyu.admin.model.entity;

import java.sql.Timestamp;
import java.util.Objects;

/**
 * The Namespace User Role Entity.
 */
public final class NamespaceUserRoleDO extends BaseDO {

    private static final long serialVersionUID = 5263871438906921744L;

    /**
     * namespace id.
     */
    private String namespaceId;

    /**
     * user key.
     */
    private String userId;

    /**
     * role key.
     */
    private String roleId;

    public NamespaceUserRoleDO() {
    }

    public NamespaceUserRoleDO(final String namespaceId, final String userId, final String roleId) {
        this.namespaceId = namespaceId;
        this.userId = userId;
        this.roleId = roleId;
    }

    /**
     * Gets the value of namespaceId.
     *
     * @return the value of namespaceId
     */
    public String getNamespaceId() {
        return namespaceId;
    }

    /**
     * Sets the namespaceId.
     *
     * @param namespaceId namespaceId
     */
    public void setNamespaceId(final String namespaceId) {
        this.namespaceId = namespaceId;
    }

    /**
     * Gets the value of userId.
     *
     * @return the value of userId
     */
    public String getUserId() {
        return userId;
    }

    /**
     * Sets the userId.
     *
     * @param userId userId
     */
    public void setUserId(final String userId) {
        this.userId = userId;
    }

    /**
     * Gets the value of roleId.
     *
     * @return the value of roleId
     */
    public String getRoleId() {
        return roleId;
    }

    /**
     * Sets the roleId.
     *
     * @param roleId roleId
     */
    public void setRoleId(final String roleId) {
        this.roleId = roleId;
    }

    /**
     * builder method.
     *
     * @return builder object.
     */
    public static NamespaceUserRoleDO.NamespaceUserRoleDOBuilder builder() {
        return new NamespaceUserRoleDO.NamespaceUserRoleDOBuilder();
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        if (!super.equals(o)) {
            return false;
        }
        NamespaceUserRoleDO that = (NamespaceUserRoleDO) o;
        return Objects.equals(namespaceId, that.namespaceId) && Objects.equals(userId, that.userId) && Objects.equals(roleId, that.roleId);
    }

    @Override
    public int hashCode() {
        return Objects.hash(super.hashCode(), namespaceId, userId, roleId);
    }

    public static final class NamespaceUserRoleDOBuilder {

        private String id;

        private Timestamp dateCreated;

        private Timestamp dateUpdated;

        private String namespaceId;

        private String userId;

        private String roleId;

        private NamespaceUserRoleDOBuilder() {
        }

        /**
         * id.
         *
         * @param id the id.
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder id(final String id) {
            this.id = id;
            return this;
        }

        /**
         * dateCreated.
         *
         * @param dateCreated the dateCreated
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder dateCreated(final Timestamp dateCreated) {
            this.dateCreated = dateCreated;
            return this;
        }

        /**
         * dateUpdated.
         *
         * @param dateUpdated the dateUpdated.
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder dateUpdated(final Timestamp dateUpdated) {
            this.dateUpdated = dateUpdated;
            return this;
        }

        /**
         * namespaceId.
         *
         * @param namespaceId the namespaceId.
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder namespaceId(final String namespaceId) {
            this.namespaceId = namespaceId;
            return this;
        }

        /**
         * userId.
         *
         * @param userId the userId.
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder userId(final String userId) {
            this.userId = userId;
            return this;
        }

        /**
         * roleId.
         *
         * @param roleId the roleId.
         * @return NamespaceUserRoleDOBuilder.
         */
        public NamespaceUserRoleDOBuilder roleId(final String roleId) {
            this.roleId = roleId;
            return this;
        }

        /**
         * build method.
         *
         * @return build object.
         */
        public NamespaceUserRoleDO build() {
            NamespaceUserRoleDO namespaceUserRoleDO = new NamespaceUserRoleDO();
            namespaceUserRoleDO.setId(id);
            namespaceUserRoleDO.setDateCreated(dateCreated);
            namespaceUserRoleDO.setDateUpdated(dateUpdated);
            namespaceUserRoleDO.setNamespaceId(namespaceId);
            namespaceUserRoleDO.setUserId(userId);
            namespaceUserRoleDO.setRoleId(roleId);
            return namespaceUserRoleDO;
        }
    }
}
