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
import org.junit.jupiter.api.MethodOrderer;
import org.junit.jupiter.api.Order;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestMethodOrder;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test cases for {@link PageHelperContextCleanup}.
 * The cases run in their order: the first one leaves a page on the thread, as a case with a mocked mapper does,
 * and the second one looks for it.
 */
@TestMethodOrder(MethodOrderer.OrderAnnotation.class)
class PageHelperContextCleanupTest {

    private static final int PAGE_NUMBER = 1;

    private static final int PAGE_SIZE = 10;

    @Order(1)
    @Test
    void testLeavesAPageWhichNoQueryConsumes() {
        PageHelper.startPage(PAGE_NUMBER, PAGE_SIZE);

        assertNotNull(PageHelper.getLocalPage());
    }

    @Order(2)
    @Test
    void testFindsNoPageOfThePreviousCase() {
        assertNull(PageHelper.getLocalPage(), "the previous case left its page on the thread");
    }
}
