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
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.utils.GsonUtils;

import java.nio.charset.StandardCharsets;
import java.security.GeneralSecurityException;
import java.security.KeyFactory;
import java.security.Signature;
import java.security.spec.X509EncodedKeySpec;
import java.util.Base64;
import java.util.List;
import java.util.Objects;

/** Signed aggregate evaluation, containing no prompt, request, sample or credential. */
public record PromptEvaluation(Binding binding, Window window, Measures measures, String signature) {

    private static final int MAX_SIGNATURE_LENGTH = 128;

    /** Verify operator trust each time an operation consumes a receipt, including rollback. */
    public void verify(final PromptRegistryPolicy.Tenant tenant, final PromptManifest manifest, final PromptReleaseSnapshot.Release canary, final long now) {
        tenant.inventory().validate(manifest);
        PromptManifest.require(manifest.identity().equals(binding.identity()) && manifest.digest().equals(binding.digest()));
        PromptManifest.require(Objects.equals(binding.evalSetVersion(), manifest.definition().target().dependencies().get("eval_set_version")));
        PromptManifest.require(manifest.definition().target().modelConfigDigest().equals(binding.modelConfigDigest()));
        PromptManifest.require(PromptManifest.identifier(binding.policyVersion()).equals(tenant.evaluation().policyVersion()));
        verifySignature(tenant.evaluation().publicKey());
        checkWindow(tenant.evaluation().window(), canary, now);
        checkMeasures(tenant.evaluation());
    }

    private void checkWindow(final PromptRegistryPolicy.Window policy, final PromptReleaseSnapshot.Release canary, final long now) {
        PromptManifest.require(window.startMillis() >= 0 && window.endMillis() >= window.startMillis() && window.endMillis() <= now);
        PromptManifest.require(policy.maxEvidenceAgeMillis() > 0 && now - window.endMillis() <= policy.maxEvidenceAgeMillis());
        long duration = window.endMillis() - window.startMillis();
        if (Objects.isNull(canary)) {
            PromptManifest.require("offline".equals(window.stage()) && window.generation() == 0);
            PromptManifest.require(policy.minOfflineWindowMillis() >= 0 && duration >= policy.minOfflineWindowMillis());
        } else {
            PromptManifest.require("online".equals(window.stage()) && window.generation() == canary.generation());
            PromptManifest.require(window.startMillis() >= canary.startedAt());
            PromptManifest.require(policy.minCanaryWindowMillis() > 0 && duration >= policy.minCanaryWindowMillis());
        }
    }

    private void checkMeasures(final PromptRegistryPolicy.Evaluation policy) {
        PromptRegistryPolicy.Thresholds thresholds = policy.thresholds();
        PromptManifest.require(policy.window().minSamples() > 0 && measures.samples() >= policy.window().minSamples());
        checkScore(measures.qualityBps(), thresholds.minQualityBps());
        checkScore(measures.safetyBps(), thresholds.minSafetyBps());
        PromptManifest.require(measures.latencyMillis() >= 0 && measures.latencyMillis() <= thresholds.maxLatencyMillis());
        PromptManifest.require(measures.costMicros() >= 0 && measures.costMicros() <= thresholds.maxCostMicros());
    }

    private static void checkScore(final int score, final int min) {
        PromptManifest.require(min >= 0 && score >= min && score <= PromptReleaseSnapshot.BUCKETS);
    }

    private void verifySignature(final String publicKey) {
        PromptManifest.require(Objects.nonNull(signature) && signature.length() <= MAX_SIGNATURE_LENGTH);
        try {
            Signature verifier = Signature.getInstance("Ed25519");
            verifier.initVerify(KeyFactory.getInstance("Ed25519").generatePublic(new X509EncodedKeySpec(Base64.getDecoder().decode(publicKey))));
            verifier.update(signedBytes());
            PromptManifest.require(verifier.verify(Base64.getDecoder().decode(signature)));
        } catch (GeneralSecurityException ex) {
            throw new IllegalArgumentException("Invalid evaluator signature");
        }
    }

    /** Canonical signed payload, excluding the signature. */
    public byte[] signedBytes() {
        PromptManifest.Identity id = binding.identity();
        List<?> fields = List.of("shenyu-prompt-evidence-v1", List.of(id.namespaceId(), id.tenant(), id.promptId(), id.promptVersion()),
                List.of(binding.digest(), binding.evalSetVersion(), binding.modelConfigDigest(), binding.policyVersion()),
                List.of(window.stage(), window.generation(), window.startMillis(), window.endMillis()),
                List.of(measures.samples(), measures.qualityBps(), measures.safetyBps(), measures.latencyMillis(), measures.costMicros()));
        return GsonUtils.getGson().toJson(fields).getBytes(StandardCharsets.UTF_8);
    }

    /** Digest, evaluation set and operator configuration covered by the signature. */
    public record Binding(PromptManifest.Identity identity, String digest, String evalSetVersion, String modelConfigDigest, String policyVersion) {
    }

    /** Evaluator's closed measurement interval for one offline candidate or live canary generation. */
    public record Window(String stage, long generation, long startMillis, long endMillis) {
    }

    /** Evaluated sample count, quality/safety basis points and latency/cost bounds. */
    public record Measures(long samples, int qualityBps, int safetyBps, long latencyMillis, long costMicros) {
    }

}
