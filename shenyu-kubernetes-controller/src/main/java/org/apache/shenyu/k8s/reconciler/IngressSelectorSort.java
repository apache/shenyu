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

package org.apache.shenyu.k8s.reconciler;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * The sort of an Ingress selector. If one path matches only requests that another path matches as well, the narrower path comes first.
 *
 * <p>The gateway takes the lowest sort among the selectors with the most conditions, so a selector with a host comes first. With
 * shenyu.matchSortFirst it takes the lowest sort of all, therefore the host also counts more than any path here.
 */
final class IngressSelectorSort {

    /**
     * Keeps every Ingress selector below every HTTPRoute selector. The score that is taken from it needs 27 bits. The lowest sort of an
     * HTTPRoute is HttpRouteParser.SORT_PRECEDENCE_BASE minus its 27 bit score, (1 << 27) + 1.
     */
    private static final int BASE = 1 << 27;

    /** Bits of the parts of a path score. The first part decides, the next one only if the parts before it are equal. */
    private static final int LITERAL_BITS = 10;

    private static final int STRICTNESS_BITS = 2;

    private static final int LENGTH_BITS = 8;

    private static final int LOOSENESS_BITS = 6;

    private static final int HOST = 1 << LITERAL_BITS + STRICTNESS_BITS + LENGTH_BITS + LOOSENESS_BITS;

    /** The strictness: what a path lets through after its literal start. */
    private static final int ANYTHING = 0;

    private static final int ANY_DEPTH = 1;

    private static final int SAME_DEPTH = 2;

    private static final int NOTHING = 3;

    /** The looseness of the wildcards. A "?" already counts in the length, so a fixed character in its place has to win here. */
    private static final int ONE_CHARACTER = 8;

    private static final int ANY_TEXT = 3;

    private static final int VARIABLE = 2;

    private static final int VARIABLE_WITH_REGEX = 1;

    /**
     * The wildcards of AntPathMatcher, which matches the ImplementationSpecific paths: segments of any depth, then those within a segment.
     * There is only one way to read the braces, so the time does not explode for a path with many of them.
     */
    private static final Pattern WILDCARD = Pattern.compile("(?:/\\*\\*)+(?:/$|(?=/|$))|\\*|\\?|\\{(?:[^/{}]|\\{[^/{}]+})++}");

    private IngressSelectorSort() {
    }

    /**
     * Get the sort of a selector.
     *
     * @param selectorData the selector with its conditions
     * @return the sort, the lowest one gets the request
     */
    static int of(final SelectorData selectorData) {
        int score = 0;
        for (ConditionData condition : CollectionUtils.emptyIfNull(selectorData.getConditionList())) {
            if (ParamTypeEnum.DOMAIN.getName().equals(condition.getParamType())) {
                score |= HOST;
            } else if (ParamTypeEnum.URI.getName().equals(condition.getParamType())) {
                score |= pathScore(condition);
            }
        }
        return BASE - score;
    }

    private static int pathScore(final ConditionData condition) {
        // the gateway trims the path as well
        final String path = condition.getParamValue().trim();
        if (OperatorEnum.MATCH.getAlias().equals(condition.getOperator())) {
            return patternScore(path);
        }
        return score(path.length(), OperatorEnum.EQ.getAlias().equals(condition.getOperator()) ? NOTHING : ANYTHING, path.length(), 0);
    }

    private static int patternScore(final String path) {
        int literal = path.length();
        int shortest = path.length();
        int strictness = NOTHING;
        // an Exact path comes before the same path as a pattern
        int looseness = 1;
        final Matcher matcher = WILDCARD.matcher(path);
        while (matcher.find()) {
            final String wildcard = matcher.group();
            final boolean anyDepth = wildcard.startsWith("/");
            // "/orders/**" also matches "/orders", but "/orders/**/items" only matches what starts with "/orders/"
            final int start = anyDepth && matcher.end() < path.length() ? matcher.start() + 1 : matcher.start();
            literal = Math.min(literal, start);
            strictness = Math.min(strictness, anyDepth ? ANY_DEPTH : SAME_DEPTH);
            shortest -= "?".equals(wildcard) ? 0 : wildcard.length();
            looseness += looseness(wildcard);
        }
        return score(literal, strictness, shortest, looseness);
    }

    private static int looseness(final String wildcard) {
        if ("?".equals(wildcard)) {
            return ONE_CHARACTER;
        }
        if (wildcard.startsWith("{")) {
            return wildcard.contains(":") ? VARIABLE_WITH_REGEX : VARIABLE;
        }
        return ANY_TEXT;
    }

    /**
     * Pack the parts of a path score, the most important one first.
     *
     * @param literal the length that all matching requests have in common
     * @param strictness what may follow
     * @param shortest the length of the shortest matching request
     * @param looseness how much the wildcards let through
     * @return the score, the highest one is the most specific path
     */
    private static int score(final int literal, final int strictness, final int shortest, final int looseness) {
        int score = limit(literal, LITERAL_BITS);
        score = score << STRICTNESS_BITS | strictness;
        score = score << LENGTH_BITS | limit(shortest - literal, LENGTH_BITS);
        return score << LOOSENESS_BITS | limit(Integer.MAX_VALUE, LOOSENESS_BITS) - limit(looseness, LOOSENESS_BITS);
    }

    private static int limit(final int value, final int bits) {
        return Math.min(value, (1 << bits) - 1);
    }
}
