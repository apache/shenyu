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

package org.apache.shenyu.admin.model.page;

import com.github.pagehelper.Page;
import com.github.pagehelper.page.PageMethod;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test case for {@link PageResultUtils}.
 */
public final class PageResultUtilsTest {

    @AfterEach
    public void tearDown() {
        PageMethod.clearPage();
    }

    @Test
    public void testEmptyResult() {
        final PageParameter pageParameter = new PageParameter(1, 10, 0);
        final CommonPager<String> result = PageResultUtils.result(pageParameter, () -> 0, ArrayList::new);
        assertEquals(result.getDataList().size(), 0);
    }

    @Test
    public void testResult() {
        final PageParameter pageParameter = new PageParameter(1, 10, 1);
        final CommonPager<String> result = PageResultUtils.result(pageParameter, () -> 1,
            () -> Collections.singletonList("result1"));
        assertEquals(result.getDataList().size(), 1);
    }

    /**
     * A query the interceptor pages clears the page itself, so only a list that runs no query
     * shows that {@code paged} clears the page it started.
     */
    @Test
    public void testPagedClearsThePageNoQueryConsumed() {
        final AtomicReference<Page<?>> pageSeenByTheList = new AtomicReference<>();
        final CommonPager<String> result = PageResultUtils.paged(new PageParameter(2, 5), () -> {
            pageSeenByTheList.set(PageMethod.getLocalPage());
            return Collections.singletonList("row");
        });

        assertEquals(2, pageSeenByTheList.get().getPageNum());
        assertEquals(5, pageSeenByTheList.get().getPageSize());
        assertNull(PageMethod.getLocalPage());
        assertEquals(Collections.singletonList("row"), result.getDataList());
        assertEquals(2, result.getPage().getCurrentPage());
        assertEquals(5, result.getPage().getPageSize());
        assertEquals(5, result.getPage().getOffset());
    }

    @Test
    public void testPagedClearsThePageWhenTheListFails() {
        assertThrows(IllegalStateException.class, () -> PageResultUtils.paged(new PageParameter(1, 10), () -> {
            throw new IllegalStateException("list failed before its query");
        }));
        assertNull(PageMethod.getLocalPage());
    }

    @Test
    public void testPagedWithoutPageParameterListsUnpaged() {
        final AtomicReference<Page<?>> pageSeenByTheList = new AtomicReference<>();
        final CommonPager<String> result = PageResultUtils.paged(null, () -> {
            pageSeenByTheList.set(PageMethod.getLocalPage());
            return Collections.singletonList("row");
        });

        assertNull(pageSeenByTheList.get());
        assertNull(result.getPage());
        assertEquals(Collections.singletonList("row"), result.getDataList());
    }
}
