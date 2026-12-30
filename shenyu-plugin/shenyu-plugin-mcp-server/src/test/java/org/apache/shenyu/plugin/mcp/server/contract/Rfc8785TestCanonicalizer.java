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

package org.apache.shenyu.plugin.mcp.server.contract;

import com.fasterxml.jackson.core.JsonFactory;
import com.fasterxml.jackson.core.StreamReadFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

import java.io.IOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Objects;

/**
 * RFC 8785 (JSON Canonicalization Scheme) canonicalizer for the MCP tools/list canonicalization fixtures: a test utility, not
 * production code.
 *
 * <p>The input is parsed with Jackson (duplicate member names are rejected) and the canonical form is written here, not by a
 * Jackson serializer: strings are escaped as RFC 8785 section 3.2.2.2 prescribes, numbers are written as the ECMA-262
 * Number::toString form of their IEEE 754 double value (section 3.2.2.3), and object members are sorted by their UTF-16 code
 * units (section 3.2.3). Every JSON number is taken as a double, so an integer that a double cannot hold is rounded the way the
 * RFC requires: 9007199254740993 (2^53 + 1) is written as 9007199254740992. A lone surrogate is rejected (section 3.2.2.2).</p>
 *
 * <p>The shortest form is searched in the double's exact round-trip interval (every n-digit decimal in it, checked with
 * Double.parseDouble), the nearest one taken, as ECMA-262 Number::toString prescribes; the rounding of the exact value alone
 * misses candidates at powers of two, where the interval is asymmetric. The tests still compare against expected literals (the
 * fixtures and a Node-generated table of the powers of two and their neighbours), not against this writer.</p>
 */
public final class Rfc8785TestCanonicalizer {

    private static final ObjectMapper MAPPER = new ObjectMapper(JsonFactory.builder()
            .enable(StreamReadFeature.STRICT_DUPLICATE_DETECTION).build());

    private static final int MAX_SIGNIFICANT_DIGITS = 17;

    private static final BigDecimal TWO = BigDecimal.valueOf(2);

    private static final int MAX_FIXED_EXPONENT = 21;

    private static final int MIN_FIXED_EXPONENT = -6;

    private static final int FIRST_UNESCAPED_CHAR = 0x20;

    private static final int UNICODE_ESCAPE_WIDTH = 4;

    private static final int HEX_RADIX = 16;

    private Rfc8785TestCanonicalizer() {
    }

    /**
     * Canonicalizes one JSON document.
     *
     * @param json the JSON text, UTF-8
     * @return the RFC 8785 canonical bytes, UTF-8
     * @throws IOException if the text is not JSON or repeats a member name
     */
    public static byte[] canonicalize(final byte[] json) throws IOException {
        final StringBuilder out = new StringBuilder();
        write(MAPPER.readTree(json), out);
        return out.toString().getBytes(StandardCharsets.UTF_8);
    }

    private static void write(final JsonNode node, final StringBuilder out) {
        if (node.isObject()) {
            writeObject(node, out);
        } else if (node.isArray()) {
            writeArray(node, out);
        } else if (node.isTextual()) {
            writeString(node.textValue(), out);
        } else if (node.isNumber()) {
            out.append(formatNumber(node.doubleValue()));
        } else {
            out.append(node.asText());
        }
    }

    private static void writeObject(final JsonNode node, final StringBuilder out) {
        final List<String> names = new ArrayList<>();
        final Iterator<String> it = node.fieldNames();
        it.forEachRemaining(names::add);
        // String.compareTo compares UTF-16 code units, which is the RFC 8785 section 3.2.3 order
        names.sort(String::compareTo);
        out.append('{');
        for (int i = 0; i < names.size(); i++) {
            if (i > 0) {
                out.append(',');
            }
            writeString(names.get(i), out);
            out.append(':');
            write(node.get(names.get(i)), out);
        }
        out.append('}');
    }

    private static void writeArray(final JsonNode node, final StringBuilder out) {
        out.append('[');
        for (int i = 0; i < node.size(); i++) {
            if (i > 0) {
                out.append(',');
            }
            write(node.get(i), out);
        }
        out.append(']');
    }

    private static void writeString(final String value, final StringBuilder out) {
        out.append('"');
        for (int i = 0; i < value.length(); i++) {
            final char c = value.charAt(i);
            checkSurrogate(value, i);
            out.append(escape(c));
        }
        out.append('"');
    }

    private static void checkSurrogate(final String value, final int index) {
        final char c = value.charAt(index);
        final boolean pairedHigh = Character.isHighSurrogate(c) && index + 1 < value.length()
                && Character.isLowSurrogate(value.charAt(index + 1));
        final boolean pairedLow = Character.isLowSurrogate(c) && index > 0 && Character.isHighSurrogate(value.charAt(index - 1));
        if (Character.isSurrogate(c) && !pairedHigh && !pairedLow) {
            throw new IllegalArgumentException("RFC 8785 section 3.2.2.2: a lone surrogate has no canonical form");
        }
    }

    private static String escape(final char c) {
        switch (c) {
            case '"':
                return "\\\"";
            case '\\':
                return "\\\\";
            case '\b':
                return "\\b";
            case '\t':
                return "\\t";
            case '\n':
                return "\\n";
            case '\f':
                return "\\f";
            case '\r':
                return "\\r";
            default:
                return c < FIRST_UNESCAPED_CHAR ? unicodeEscape(c) : String.valueOf(c);
        }
    }

    private static String unicodeEscape(final char c) {
        final StringBuilder hex = new StringBuilder(Integer.toString(c, HEX_RADIX));
        while (hex.length() < UNICODE_ESCAPE_WIDTH) {
            hex.insert(0, '0');
        }
        return "\\u" + hex;
    }

    /**
     * Writes a double as ECMA-262 Number::toString does (RFC 8785 section 3.2.2.3).
     *
     * @param value the IEEE 754 double
     * @return the canonical number literal
     */
    public static String formatNumber(final double value) {
        if (Double.isNaN(value) || Double.isInfinite(value)) {
            throw new IllegalArgumentException("RFC 8785 section 3.2.2.3: NaN and Infinity have no canonical form");
        }
        if (value == 0) {
            return "0";
        }
        if (value < 0) {
            return "-" + formatNumber(-value);
        }
        final BigDecimal shortest = shortestRoundTrip(value);
        final String digits = shortest.unscaledValue().toString();
        return layout(digits, digits.length() - shortest.scale());
    }

    /**
     * The fewest significant digits that read back as the same double, nearest to the exact value (ECMA-262 6.1.6.1.20 step 5,
     * RFC 8785 section 3.2.2.3).
     *
     * <p>The double's round-trip interval is computed exactly: its bounds are the midpoints between the double and its two
     * neighbouring doubles (at a power of two the lower half is half as wide, since the neighbour below is closer), and a bound
     * itself reads back as this double only when the significand is even (the parse rounds half to even). For n = 1 to 17 every
     * n-digit decimal in the interval is listed (the interval's ends rounded to n digits give its first and last one) and checked
     * with {@link Double#parseDouble}; at the first n with a candidate that reads back, the one nearest to the exact value is
     * taken, the one with the even last digit on a tie.</p>
     */
    private static BigDecimal shortestRoundTrip(final double value) {
        final BigDecimal exact = new BigDecimal(value);
        final BigDecimal below = new BigDecimal(Math.nextDown(value));
        final double next = Math.nextUp(value);
        final BigDecimal above = Double.isInfinite(next) ? exact.add(new BigDecimal(Math.ulp(value))) : new BigDecimal(next);
        final BigDecimal low = exact.add(below).divide(TWO);
        final BigDecimal high = exact.add(above).divide(TWO);
        for (int digits = 1; digits <= MAX_SIGNIFICANT_DIGITS; digits++) {
            final BigDecimal chosen = nearestCandidate(value, exact, low, high, digits);
            if (Objects.nonNull(chosen)) {
                return chosen.stripTrailingZeros();
            }
        }
        throw new IllegalStateException("no decimal of at most 17 digits reads back as " + value);
    }

    /**
     * The n-digit decimal in [low, high] that reads back as the value and is nearest to its exact value (the even last digit on a
     * tie), or null if none reads back. The interval can cross a power of ten, so both decimal exponents of its ends are tried.
     */
    private static BigDecimal nearestCandidate(final double value, final BigDecimal exact, final BigDecimal low, final BigDecimal high, final int digits) {
        BigDecimal best = null;
        BigInteger bestDigits = null;
        BigDecimal bestDistance = null;
        final int lowShift = exponentOf(low) - digits + 1;
        final int highShift = exponentOf(high) - digits + 1;
        for (int shift : lowShift == highShift ? new int[] {lowShift} : new int[] {lowShift, highShift}) {
            final BigInteger first = low.scaleByPowerOfTen(-shift).setScale(0, RoundingMode.CEILING).toBigIntegerExact()
                    .max(BigInteger.TEN.pow(digits - 1));
            final BigInteger last = high.scaleByPowerOfTen(-shift).setScale(0, RoundingMode.FLOOR).toBigIntegerExact()
                    .min(BigInteger.TEN.pow(digits).subtract(BigInteger.ONE));
            for (BigInteger k = first; k.compareTo(last) <= 0; k = k.add(BigInteger.ONE)) {
                final BigDecimal candidate = new BigDecimal(k, -shift);
                if (Double.parseDouble(candidate.toString()) != value) {
                    continue;
                }
                final BigDecimal distance = candidate.subtract(exact).abs();
                if (nearer(distance, k, bestDistance, bestDigits)) {
                    best = candidate;
                    bestDigits = k;
                    bestDistance = distance;
                }
            }
        }
        return best;
    }

    /** Whether a candidate beats the best so far: nearer to the exact value, or as near with an even last digit (the best's odd). */
    private static boolean nearer(final BigDecimal distance, final BigInteger digits, final BigDecimal bestDistance, final BigInteger bestDigits) {
        if (Objects.isNull(bestDistance)) {
            return true;
        }
        final int order = distance.compareTo(bestDistance);
        return order < 0 || order == 0 && !digits.testBit(0) && bestDigits.testBit(0);
    }

    /** The decimal exponent of a positive BigDecimal: floor(log10(x)). */
    private static int exponentOf(final BigDecimal x) {
        return x.precision() - x.scale() - 1;
    }

    /**
     * Lays out k significant digits with decimal exponent n (value = digits x 10^(n - k)) as ECMA-262 7.1.12.1 steps 6-10.
     */
    private static String layout(final String digits, final int n) {
        final int k = digits.length();
        if (k <= n && n <= MAX_FIXED_EXPONENT) {
            return digits + "0".repeat(n - k);
        }
        if (0 < n && n <= MAX_FIXED_EXPONENT) {
            return digits.substring(0, n) + "." + digits.substring(n);
        }
        if (MIN_FIXED_EXPONENT < n && n <= 0) {
            return "0." + "0".repeat(-n) + digits;
        }
        final int exponent = n - 1;
        final String mantissa = k == 1 ? digits : digits.charAt(0) + "." + digits.substring(1);
        return mantissa + "e" + (exponent < 0 ? "-" : "+") + Math.abs(exponent);
    }
}
