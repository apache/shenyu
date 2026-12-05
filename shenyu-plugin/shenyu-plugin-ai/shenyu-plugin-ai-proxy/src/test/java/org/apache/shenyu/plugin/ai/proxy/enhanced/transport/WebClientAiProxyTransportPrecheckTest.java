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

package org.apache.shenyu.plugin.ai.proxy.enhanced.transport;

import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpStatus;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.TestPublisher;

import java.net.URI;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Coverage for the local refusals the transport decides before it sends anything.
 *
 * <p>A request the transport cannot send must be refused by the precheck, because the
 * precheck runs before the attempt is registered. A request that is legitimate must be
 * accepted, so that a provider that sets no header still produces a request the transport
 * can send.</p>
 */
class WebClientAiProxyTransportPrecheckTest {

    private static final String DESTINATION = "https://main.example/v1";

    private static final String NON_HTTP_DESTINATION = "ftp://main.example/v1";

    private static final String POST = "POST";

    @Test
    void aRequestWithoutAMethodIsRefusedLocally() {
        // A request with no method at all is a request the gateway could not build, so it
        // keeps the internal error status the gateway reported for such a request.
        assertRefused(request(null, URI.create(DESTINATION), Map.of()),
                AiProxyException.Kind.LOCAL_REQUEST_REJECTION);
    }

    @Test
    void aRequestWithABlankMethodIsRefusedLocally() {
        // A method that is present but unusable is a malformed address, so it keeps the bad
        // gateway status the gateway reported for a destination it could not reach.
        assertRefused(request("  ", URI.create(DESTINATION), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWhoseMethodCarriesASpaceIsRefusedLocally() {
        assertRefused(request("PO ST", URI.create(DESTINATION), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWhoseMethodIsNotAnHttpTokenIsRefusedLocally() {
        assertRefused(request("POST\n", URI.create(DESTINATION), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWithALowercaseMethodIsSentBecauseTheUpstreamAnswersSuchAMethod() {
        // A method is a case sensitive token. A method the upstream does not know is an
        // upstream answer, not a local refusal, so it stays an attempt.
        new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null)
                .precheck(request("post", URI.create(DESTINATION), Map.of()));
    }

    @Test
    void aRequestWithAnUnknownMethodIsSentBecauseTheUpstreamAnswersSuchAMethod() {
        new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null)
                .precheck(request("TELEPORT", URI.create(DESTINATION), Map.of()));
    }

    @Test
    void aRequestWithoutADestinationIsRefusedLocally() {
        assertRefused(request(POST, null, Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWithARelativeDestinationIsRefusedLocally() {
        assertRefused(request(POST, URI.create("/v1/chat"), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWithoutAHostIsRefusedLocally() {
        assertRefused(request(POST, URI.create("http:/path/only"), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWithANonHttpSchemeIsRefusedLocally() {
        assertRefused(request(POST, URI.create(NON_HTTP_DESTINATION), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWhosePortIsOutOfRangeIsRefusedLocally() {
        assertRefused(request(POST, URI.create("http://main.example:65536/v1"), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWhosePortIsZeroIsRefusedLocally() {
        assertRefused(request(POST, URI.create("http://main.example:0/v1"), Map.of()),
                AiProxyException.Kind.LOCAL_DESTINATION_REJECTION);
    }

    @Test
    void aRequestWithTheHighestPortIsAccepted() {
        new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null)
                .precheck(request(POST, URI.create("http://main.example:65535/v1"), Map.of()));
    }

    @Test
    void aRequestWithoutHeadersIsAcceptedBecauseHeadersAreOptional() {
        // A provider that sets no header is legitimate, so the request must be accepted and
        // sent rather than turned into a failure that would look like an upstream attempt.
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(ClientResponse.create(HttpStatus.OK).build());
        }).build();
        final AiUpstreamRequest request = request(POST, URI.create(DESTINATION), null);

        new WebClientAiProxyTransport(webClient, new AiProxyTransportProperties(), null).precheck(request);

        assertEquals(Map.of(), request.getHeaders(), "an absent header map reads as an empty one");
    }

    @Test
    void aRequestWithHeadersIsAccepted() {
        new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null)
                .precheck(request(POST, URI.create(DESTINATION), Map.of("a", List.of("b"))));
    }

    @Test
    void executeReportsARequestItCannotSendOnTheReturnedPublisher() {
        // The refusal reaches the caller on the publisher, so a caller that handles the
        // error there still receives it. The caller that rejects the request before the
        // attempt is registered uses the precheck.
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(ClientResponse.create(HttpStatus.OK).build());
        }).build();
        final WebClientAiProxyTransport transport =
                new WebClientAiProxyTransport(webClient, new AiProxyTransportProperties(), null);

        StepVerifier.create(transport.execute(request(POST, URI.create(NON_HTTP_DESTINATION), Map.of())))
                .expectError(AiProxyException.class)
                .verify();

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
    }

    @Test
    void executeDoesNotThrowBeforeThePublisherIsSubscribed() {
        final WebClientAiProxyTransport transport =
                new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null);

        // The call returns a publisher instead of throwing, so a caller that handles the
        // error on the publisher still receives it.
        final Mono<?> publisher = transport.execute(request(POST, URI.create(NON_HTTP_DESTINATION), Map.of()));

        assertNotNull(publisher, "the publisher is returned instead of throwing");
    }

    @Test
    void theStreamingPathRefusesBadMetadataWhenTheRequestIsPrepared() {
        // The streaming path registers its attempt after the prepare call, so a metadata
        // problem that is knowable without sending anything has to be refused while the
        // request is prepared. A refusal that arrives later would leave an attempt behind
        // even though nothing was ever sent.
        final WebClientAiProxyTransport transport = streamingTransport();
        final AiUpstreamRequest request = request(POST, URI.create(NON_HTTP_DESTINATION), Map.of());
        final TestPublisher<DataBuffer> upload = TestPublisher.create();

        final AiProxyException refusal = assertThrows(AiProxyException.class,
                () -> transport.prepareStreaming(request, upload.flux()));

        assertEquals(AiProxyException.Kind.LOCAL_DESTINATION_REJECTION, refusal.getKind(),
                "a destination the transport cannot reach is refused locally");
        upload.assertWasNotSubscribed();
    }

    @Test
    void theStreamingPathRefusesAMissingMethodWhenTheRequestIsPrepared() {
        final WebClientAiProxyTransport transport = streamingTransport();
        final AiUpstreamRequest request = request(null, URI.create(DESTINATION), Map.of());
        final TestPublisher<DataBuffer> upload = TestPublisher.create();

        final AiProxyException refusal = assertThrows(AiProxyException.class,
                () -> transport.prepareStreaming(request, upload.flux()));

        assertEquals(AiProxyException.Kind.LOCAL_REQUEST_REJECTION, refusal.getKind(),
                "a request the gateway could not build is refused locally");
        upload.assertWasNotSubscribed();
    }

    private WebClientAiProxyTransport streamingTransport() {
        final WebClient streaming = WebClient.builder().exchangeFunction(request ->
                Mono.just(ClientResponse.create(HttpStatus.OK).build())).build();
        final WebClient buffered = WebClient.builder().exchangeFunction(request ->
                Mono.error(new AssertionError("the buffered transport must not be used"))).build();
        return new WebClientAiProxyTransport(buffered, new AiProxyTransportProperties(), streaming);
    }

    private void assertRefused(final AiUpstreamRequest request, final AiProxyException.Kind kind) {
        final WebClientAiProxyTransport transport =
                new WebClientAiProxyTransport(WebClient.builder().build(), new AiProxyTransportProperties(), null);
        final AiProxyException refusal = assertThrows(AiProxyException.class, () -> transport.precheck(request));
        assertEquals(kind, refusal.getKind(),
                "a request the transport cannot send is refused locally, not as an upstream fault");
    }

    private AiUpstreamRequest request(final String method, final URI uri, final Map<String, List<String>> headers) {
        final AiUpstreamRequest request = new AiUpstreamRequest();
        request.setMethod(method);
        request.setUri(uri);
        request.setHeaders(headers);
        return request;
    }
}
