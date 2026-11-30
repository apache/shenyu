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

package org.apache.shenyu.web.diagnostics;

import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;

import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * Gateway-local Divide evidence in a bounded UTF-8 JSON array. Each accepted row is complete.
 */
final class DivideEligibilityCollector implements SectionCollector {

    private static final String NAME = "divide-upstream-eligibility";

    private final DivideEligibilityEvidence evidence;

    DivideEligibilityCollector(final DivideEligibilityEvidence evidence) {
        this.evidence = evidence;
    }

    @Override
    public String name() {
        return NAME;
    }

    @Override
    public DiagnosticSection collect(final DiagnosticBudget budget) {
        long observedAt = System.currentTimeMillis();
        if (Objects.isNull(evidence)) {
            return DiagnosticSection.of(NAME, SectionStatus.UNSUPPORTED, observedAt, 0L, "Divide evidence unavailable");
        }
        final long start = System.nanoTime();
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        if (budget.maxBytes() < 2) {
            return DiagnosticSection.truncated(NAME, observedAt, 0L, new byte[0], "No space for a row");
        }
        bytes.write('[');
        boolean complete = evidence.observe(budget::shouldStop, row -> {
            byte[] line = GsonUtils.getInstance().toJson(row).getBytes(StandardCharsets.UTF_8);
            int separator = bytes.size() == 1 ? 0 : 1;
            if (budget.shouldStop() || line.length + separator >= budget.maxBytes() - bytes.size()) {
                return false;
            }
            if (separator > 0) {
                bytes.write(',');
            }
            bytes.writeBytes(line);
            return true;
        });
        bytes.write(']');
        long duration = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
        return complete ? DiagnosticSection.ok(NAME, observedAt, duration, bytes.toByteArray())
                : DiagnosticSection.truncated(NAME, observedAt, duration, bytes.toByteArray(), "Partial Divide evidence");
    }
}
