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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure;

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiUpstreamStatusException}, {@link AiStatusFailure} and {@link AiStatusFailureClassifier}.
 */
class AiStatusFailureClassifierTest {

    @Test
    void testUpstreamStatusExceptionMessageAndCredentialFlag() {
        AiUpstreamStatusException plain = new AiUpstreamStatusException(503);
        AiUpstreamStatusException credential = new AiUpstreamStatusException(401, true);

        assertEquals("AI upstream returned HTTP 503", plain.getMessage());
        assertFalse(plain.credentialFailure());
        assertEquals("AI upstream returned HTTP 401", credential.getMessage());
        assertTrue(credential.credentialFailure());
    }

    @Test
    void testConstructorRejectsNullDependencies() {
        AiProxyRetryProperties.CredentialFailureFallbackProperties properties =
                new AiProxyRetryProperties.CredentialFailureFallbackProperties();
        AiProxyProtocolFactory protocols = new AiProxyProtocolFactory(List.of());

        assertThrows(NullPointerException.class, () -> new AiStatusFailureClassifier(null, protocols));
        assertThrows(NullPointerException.class, () -> new AiStatusFailureClassifier(properties, null));
    }

    @Test
    void testClassifyWithoutCredentialTargetForwardsUnclassifiedFailure() {
        AiStatusFailureClassifier classifier = new AiStatusFailureClassifier(
                new AiProxyRetryProperties.CredentialFailureFallbackProperties(),
                new AiProxyProtocolFactory(List.of()));
        AiUpstreamResponse response = new AiUpstreamResponse(500, Map.of(), Flux.just("boom".getBytes(StandardCharsets.UTF_8)));

        StepVerifier.create(classifier.classify(response, Optional.empty(), failure -> {
            assertSame(response, failure.response());
            assertFalse(failure.credentialFailure());
            return reactor.core.publisher.Mono.just(failure);
        }))
                .expectNextCount(1)
                .verifyComplete();
    }

    @Test
    void testClassifyRejectsNullArguments() {
        AiStatusFailureClassifier classifier = new AiStatusFailureClassifier(
                new AiProxyRetryProperties.CredentialFailureFallbackProperties(),
                new AiProxyProtocolFactory(List.of()));
        AiUpstreamResponse response = new AiUpstreamResponse(500, Map.of(), Flux.empty());

        assertThrows(NullPointerException.class,
                () -> classifier.classify(null, Optional.empty(), failure -> reactor.core.publisher.Mono.empty()));
        assertThrows(NullPointerException.class,
                () -> classifier.classify(response, null, failure -> reactor.core.publisher.Mono.empty()));
        assertThrows(NullPointerException.class, () -> classifier.classify(response, Optional.empty(), null));
    }
}
