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

package org.apache.shenyu.admin;

import com.github.pagehelper.PageHelper;
import org.junit.jupiter.api.extension.AfterEachCallback;
import org.junit.jupiter.api.extension.ExtensionContext;

/**
 * Clears the paging context of PageHelper after every test of this module.
 * A service which pages a query sets that context before its first MyBatis query, and that query consumes it.
 * A test whose mapper is a mock runs no query, so the context stays on the thread, and the next real query on
 * that thread, which may belong to another test, is paged with it.
 * The extension is registered for every test in {@code META-INF/services/org.junit.jupiter.api.extension.Extension}.
 */
public final class PageHelperContextCleanup implements AfterEachCallback {

    @Override
    public void afterEach(final ExtensionContext context) {
        PageHelper.clearPage();
    }
}
