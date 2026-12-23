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

package org.apache.shenyu.springboot.starter.ai.ledger;

import org.apache.shenyu.common.ledger.LedgerPriceBook;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.beans.factory.config.ConfigurableListableBeanFactory;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.web.reactive.function.server.RouterFunction;
import org.springframework.web.reactive.function.server.RouterFunctions;
import org.springframework.web.reactive.function.server.ServerResponse;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import static org.springframework.web.reactive.function.server.RequestPredicates.GET;

/** Opt-in ledger using existing observation and logging extension points, with no new accounting debit. */
@Configuration(proxyBeanMethods = false)
@ConditionalOnProperty(value = "shenyu.ai.usage-ledger.enabled", havingValue = "true")
public class AiUsageLedgerConfiguration {

    private static final String PREFIX = "shenyu.ai.usage-ledger.";

    private static final int DEFAULT_STORE_CAPACITY = 10000;

    private static final int MAX_PRICE_CONFIGURATION_LENGTH = 65536;

    private static final int MAX_PRICE_COUNT = 64;

    private static final int DEFAULT_QUEUE_CAPACITY = 1024;

    private static final int MAX_EXPORT_LIMIT_DIGITS = 4;

    private static final String PRICE_VERSION_FIELD = "version";

    private static final String PRICE_SOURCE_FIELD = "source";

    private static final String PRICE_PROVIDER_FIELD = "provider";

    private static final String PRICE_MODEL_FIELD = "model";

    private static final String PRICE_CLIENT_PROTOCOL_FIELD = "clientProtocol";

    private static final String PRICE_CURRENCY_FIELD = "currency";

    private static final String PRICE_FROM_FIELD = "from";

    private static final String PRICE_UNTIL_FIELD = "until";

    private static final String PRICE_INPUT_PER_MILLION_FIELD = "inputPerMillion";

    private static final String PRICE_OUTPUT_PER_MILLION_FIELD = "outputPerMillion";

    private static final Set<String> REQUIRED_PRICE_FIELDS = Set.of(PRICE_VERSION_FIELD, PRICE_SOURCE_FIELD, PRICE_PROVIDER_FIELD, PRICE_MODEL_FIELD,
            PRICE_CLIENT_PROTOCOL_FIELD, PRICE_CURRENCY_FIELD, PRICE_FROM_FIELD, PRICE_INPUT_PER_MILLION_FIELD, PRICE_OUTPUT_PER_MILLION_FIELD);

    private static final Set<String> ALLOWED_PRICE_FIELDS = Set.of(PRICE_VERSION_FIELD, PRICE_SOURCE_FIELD, PRICE_PROVIDER_FIELD, PRICE_MODEL_FIELD,
            PRICE_CLIENT_PROTOCOL_FIELD, PRICE_CURRENCY_FIELD, PRICE_FROM_FIELD, PRICE_UNTIL_FIELD, PRICE_INPUT_PER_MILLION_FIELD, PRICE_OUTPUT_PER_MILLION_FIELD);

    private static final String ERROR_FIELD = "error";

    private static final String LIMIT_PARAMETER = "limit";

    private static final String DEFAULT_EXPORT_LIMIT = "100";

    private static final String INVALID_LEDGER_QUERY = "INVALID_LEDGER_QUERY";

    private static final String INVALID_PRICE_FIELDS = "Unknown or invalid price fields";

    private static final String OBSERVER = "aiUsageLedgerObserver";

    /**
     * Explicit clock, application replaceable without taking over unrelated clocks.
     * @return UTC observation clock
     */
    @Bean(name = "aiUsageLedgerClock")
    @ConditionalOnMissingBean(name = "aiUsageLedgerClock")
    public Clock ledgerClock() {
        return Clock.systemUTC();
    }

    /**
     * Bounded volatile reference sink.
     * @param environment trusted deployment configuration
     * @return finite store
     */
    @Bean
    @ConditionalOnMissingBean(UsageLedgerStore.class)
    public UsageLedgerStore ledgerStore(final Environment environment) {
        return new InMemoryUsageLedger(environment.getProperty(PREFIX + "store-capacity", Integer.class, DEFAULT_STORE_CAPACITY),
                Duration.parse(environment.getProperty(PREFIX + "retention", "PT24H")));
    }

    /**
     * Install operator prices only; absent prices remain unknown.
     * @param environment trusted deployment configuration
     * @return atomically replaceable price book
     */
    @Bean
    @ConditionalOnMissingBean(LedgerPriceBook.class)
    public LedgerPriceBook ledgerPrices(final Environment environment) {
        String source = environment.getProperty(PREFIX + "prices", "[]");
        if (source.length() > MAX_PRICE_CONFIGURATION_LENGTH) {
            throw new IllegalArgumentException("Price configuration is too large");
        }
        return parsePrices(source);
    }

    private static LedgerPriceBook parsePrices(final String source) {
        try {
            JsonNode array = priceJsonMapper().readTree(source);
            if (!array.isArray() || array.size() > MAX_PRICE_COUNT) {
                throw new IllegalArgumentException("Invalid price array");
            }
            List<LedgerPriceBook.Price> prices = new ArrayList<>();
            for (JsonNode node : array) {
                prices.add(parsePrice(node));
            }
            return new LedgerPriceBook(prices);
        } catch (Exception error) {
            throw new IllegalArgumentException("Invalid AI usage price configuration");
        }
    }

    private static ObjectMapper priceJsonMapper() {
        return new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
                .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS).enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    }

    private static LedgerPriceBook.Price parsePrice(final JsonNode node) {
        validatePriceFields(node);
        return new LedgerPriceBook.Price(text(node, PRICE_VERSION_FIELD), text(node, PRICE_SOURCE_FIELD), text(node, PRICE_PROVIDER_FIELD),
                text(node, PRICE_MODEL_FIELD), text(node, PRICE_CLIENT_PROTOCOL_FIELD), text(node, PRICE_CURRENCY_FIELD), Instant.parse(text(node, PRICE_FROM_FIELD)),
                until(node), node.get(PRICE_INPUT_PER_MILLION_FIELD).decimalValue(), node.get(PRICE_OUTPUT_PER_MILLION_FIELD).decimalValue());
    }

    private static void validatePriceFields(final JsonNode node) {
        if (!node.isObject()) {
            throw new IllegalArgumentException(INVALID_PRICE_FIELDS);
        }
        Set<String> fields = new HashSet<>();
        node.fieldNames().forEachRemaining(fields::add);
        if (!fields.containsAll(REQUIRED_PRICE_FIELDS) || !ALLOWED_PRICE_FIELDS.containsAll(fields)) {
            throw new IllegalArgumentException(INVALID_PRICE_FIELDS);
        }
        if (!node.path(PRICE_INPUT_PER_MILLION_FIELD).isNumber() || !node.path(PRICE_OUTPUT_PER_MILLION_FIELD).isNumber()) {
            throw new IllegalArgumentException(INVALID_PRICE_FIELDS);
        }
    }

    private static Instant until(final JsonNode node) {
        return !node.has(PRICE_UNTIL_FIELD) || node.get(PRICE_UNTIL_FIELD).isNull() ? null : Instant.parse(text(node, PRICE_UNTIL_FIELD));
    }

    /**
     * Map only trusted current context; absent attribution is not fabricated.
     * @param environment deployment namespace
     * @return replaceable attribution SPI
     */
    @Bean
    @ConditionalOnMissingBean(LedgerAttributionResolver.class)
    public LedgerAttributionResolver ledgerAttribution(final Environment environment) {
        return LedgerAttributionResolver.fromContext(environment.getProperty(PREFIX + "namespace"));
    }

    /**
     * Reuse normalized usage, keeping richer #7955 mappings behind an explicit SPI.
     * @return quantity mapper
     */
    @Bean
    @ConditionalOnMissingBean(LedgerUsageResolver.class)
    public LedgerUsageResolver ledgerQuantities() {
        return LedgerUsageResolver.currentContract();
    }

    /**
     * Reuse the existing bounded log collector and logging queue metrics.
     * @param environment queue capacity
     * @param store application-owned sink
     * @return owned collector, closed on context shutdown
     */
    @Bean(initMethod = "start", destroyMethod = "close")
    public UsageLedgerCollector ledgerCollector(final Environment environment, final UsageLedgerStore store) {
        return new UsageLedgerCollector(environment.getProperty(PREFIX + "queue-capacity", Integer.class, DEFAULT_QUEUE_CAPACITY), store);
    }

    /**
     * Bind the existing per-attempt and logical observation contract.
     * @param prices operator prices
     * @param collector asynchronous delivery
     * @param attribution trusted attribution
     * @param quantities shared normalized counts
     * @param clock observation clock
     * @return recorder without creating another independently selected observer bean
     */
    @Bean
    public AiUsageLedgerRecorder ledgerRecorder(final LedgerPriceBook prices, final UsageLedgerCollector collector,
                                               final LedgerAttributionResolver attribution, final LedgerUsageResolver quantities,
                                               @Qualifier("aiUsageLedgerClock") final Clock clock) {
        return new AiUsageLedgerRecorder(prices, collector, attribution, quantities, clock);
    }

    /**
     * Explicit canonical fanout preserves preexisting application sinks exactly once.
     * @param recorder ledger mapping
     * @param factory application observers, excluding this bean before instantiation
     * @return explicit composite
     */
    @Bean(name = OBSERVER)
    @ConditionalOnMissingBean(name = OBSERVER)
    public AiCallObserver ledgerObserver(final AiUsageLedgerRecorder recorder, final ConfigurableListableBeanFactory factory) {
        List<AiCallObserver> delegates = Arrays.stream(factory.getBeanNamesForType(AiCallObserver.class))
                .filter(name -> !OBSERVER.equals(name)).map(name -> factory.getBean(name, AiCallObserver.class)).toList();
        return new LedgerObserver(recorder, delegates);
    }

    /**
     * Authorized query/revaluation API.
     * @param store bounded sink
     * @param prices operator prices
     * @param clock explicit clock
     * @return metadata-only service
     */
    @Bean
    public UsageLedgerService ledgerService(final UsageLedgerStore store, final LedgerPriceBook prices,
                                            @Qualifier("aiUsageLedgerClock") final Clock clock) {
        return new UsageLedgerService(store, prices, clock);
    }

    /**
     * Optional read-only HTTP export requires an application security adapter.
     * @param service ledger queries
     * @param authorizers trusted principal-to-scope mapping
     * @return authenticated bounded route
     */
    @Bean
    @ConditionalOnProperty(value = PREFIX + "exports-enabled", havingValue = "true")
    public RouterFunction<ServerResponse> ledgerExports(final UsageLedgerService service, final ObjectProvider<LedgerExportAuthorizer> authorizers) {
        LedgerExportAuthorizer authorizer = authorizers.getIfAvailable();
        if (Objects.isNull(authorizer)) {
            throw new IllegalStateException("Ledger HTTP export requires an application authorizer");
        }
        return RouterFunctions.route(GET("/shenyu/ai/usage-ledger"), request -> {
            if (request.queryParams().keySet().stream().anyMatch(name -> !LIMIT_PARAMETER.equals(name))) {
                return ServerResponse.badRequest().bodyValue(Map.of(ERROR_FIELD, INVALID_LEDGER_QUERY));
            }
            String value = request.queryParam(LIMIT_PARAMETER).orElse(DEFAULT_EXPORT_LIMIT);
            Mono<UsageLedgerStore.Scope> scope = request.principal().switchIfEmpty(Mono.error(new UnauthenticatedException()))
                    .flatMap(authorizer::authorize).switchIfEmpty(Mono.error(new SecurityException()));
            return scope.flatMap(authorized -> Mono.fromCallable(() -> {
                if (value.length() > MAX_EXPORT_LIMIT_DIGITS) {
                    throw new IllegalArgumentException("Invalid export limit");
                }
                return service.export(authorized, Integer.parseInt(value));
            }).subscribeOn(Schedulers.boundedElastic()))
                    .flatMap(result -> ServerResponse.ok().contentType(MediaType.APPLICATION_JSON).bodyValue(result))
                    .onErrorResume(UnauthenticatedException.class, error -> ServerResponse.status(HttpStatus.UNAUTHORIZED)
                            .bodyValue(Map.of(ERROR_FIELD, "AUTHENTICATION_REQUIRED")))
                    .onErrorResume(SecurityException.class, error -> ServerResponse.status(HttpStatus.FORBIDDEN)
                            .bodyValue(Map.of(ERROR_FIELD, "LEDGER_ACCESS_DENIED")))
                    .onErrorResume(IllegalArgumentException.class, error -> ServerResponse.badRequest().bodyValue(Map.of(ERROR_FIELD, INVALID_LEDGER_QUERY)))
                    .onErrorResume(RuntimeException.class, error -> ServerResponse.status(HttpStatus.SERVICE_UNAVAILABLE)
                            .bodyValue(Map.of(ERROR_FIELD, "LEDGER_UNAVAILABLE")));
        });
    }

    private static String text(final JsonNode node, final String field) {
        if (!node.path(field).isTextual()) {
            throw new IllegalArgumentException("Invalid price text");
        }
        return node.get(field).textValue();
    }

    private static final class UnauthenticatedException extends RuntimeException {
    }
}
