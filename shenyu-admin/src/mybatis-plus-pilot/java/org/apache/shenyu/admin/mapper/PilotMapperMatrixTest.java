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

package org.apache.shenyu.admin.mapper;

import org.apache.ibatis.plugin.Interceptor;
import org.apache.ibatis.session.SqlSession;
import org.apache.ibatis.session.SqlSessionFactory;
import org.apache.shenyu.admin.mapper.pilot.TagMapperPilot;
import org.springframework.core.io.Resource;

import javax.sql.DataSource;
import java.sql.SQLException;

/** Runs the native contract and the isolated Tag pilot against the same Admin schema. */
public final class PilotMapperMatrixTest extends NativeMapperMatrixTest {

    @Override
    protected SqlSessionFactory buildFactory(final DataSource source, final String dialect, final Resource[] mappers,
                                             final Interceptor[] plugins, final String handlers) throws Exception {
        return TagMapperPilot.buildFactory(source, dialect, mappers, plugins, handlers);
    }

    @Override
    protected void verifyTag(final SqlSession session) throws SQLException {
        super.verifyTag(session);
        TagMapperPilot.verifyCrud(session);
    }
}
