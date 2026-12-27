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

package org.apache.shenyu.common.utils;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link RewriteHandleUtils}.
 */
public final class RewriteHandleUtilsTest {

    @Test
    public void testApplicableExpressions() {
        assertNull(RewriteHandleUtils.applicabilityProblem(null, null));
        assertNull(RewriteHandleUtils.applicabilityProblem("", "/new"));
        assertNull(RewriteHandleUtils.applicabilityProblem("test", null));
        assertNull(RewriteHandleUtils.applicabilityProblem("(test)", "/new/$1"));
        assertNull(RewriteHandleUtils.applicabilityProblem("/shenyu/test", "/new"));
        assertNull(RewriteHandleUtils.applicabilityProblem("/shenyu/{id}", "/target/{id}"));
        assertNull(RewriteHandleUtils.applicabilityProblem("/price/{id}", "/target/${id}"));
        assertNull(RewriteHandleUtils.applicabilityProblem("/price/{id}", "/target/${literal}"));
        assertNull(RewriteHandleUtils.applicabilityProblem("^/orders/(?<id>[0-9]{4})$", "/items/${id}"));
    }

    @Test
    public void testPathPlaceholdersAndQuantifiedNamedGroupsUseDifferentBranches() {
        assertEquals("/price/".length(), RewriteHandleUtils.pathPlaceholderStart("/price/{id}", "/target/${id}"));
        final String quantified = "^/orders/(?<id>[0-9]{4})$";
        assertEquals(RewriteHandleUtils.GUARDED_REGEX, RewriteHandleUtils.pathPlaceholderStart(quantified, "/items/${id}"));
        final int ordinary = RewriteHandleUtils.pathPlaceholderStart(quantified, "/items/$1");
        assertTrue(ordinary < 0 && ordinary != RewriteHandleUtils.GUARDED_REGEX);
    }

    @Test
    public void testMissingGroupReferenceIsReported() {
        final String problem = RewriteHandleUtils.applicabilityProblem("test", "/new/$1");
        assertNotNull(problem);
        assertTrue(problem.startsWith("invalid replacement template"));
        assertNotNull(RewriteHandleUtils.applicabilityProblem("^/orders/(?<id>[0-9]{4})$", "/items/${missing}"));
    }

    @Test
    public void testBareDollarIsKeptLiteral() {
        // re2j keeps a bare dollar literal, so the rule applies and the replacement is not a template error
        assertNull(RewriteHandleUtils.applicabilityProblem("test", "/v1/$$"));
        assertNull(RewriteHandleUtils.applicabilityProblem("test", "/v1/$"));
    }

    @Test
    public void testUnsupportedConstructsAreReported() {
        // the plugin matches with re2j, so a rule re2j cannot compile must be rejected here
        for (String regex : new String[] {"foo(?=bar)", "(?<=a)b", "(a)\\1", "a++b", "(?x)^/orders/[0-9]+$"}) {
            final String problem = RewriteHandleUtils.applicabilityProblem(regex, "/new");
            assertNotNull(problem, regex + " must be rejected");
            assertTrue(problem.startsWith("invalid regular expression"), problem);
        }
    }

    @Test
    public void testUnclosedGroupIsReported() {
        final String problem = RewriteHandleUtils.applicabilityProblem("(test", "/new");
        assertNotNull(problem);
        assertTrue(problem.startsWith("invalid regular expression"));
    }

    @Test
    public void testTrailingBackslashExpressionIsReported() {
        // appending the empty alternative would turn the trailing backslash into an escaped pipe
        final String problem = RewriteHandleUtils.applicabilityProblem("test\\", "/new");
        assertNotNull(problem);
        assertTrue(problem.startsWith("invalid regular expression"));
    }
}
