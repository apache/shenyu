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

import com.google.gson.Gson;
import org.apache.shenyu.common.dto.convert.rule.sticky.StickySessionConfig;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.plugin.divide.sticky.StickySessionAffinity;
import org.springframework.http.HttpCookie;
import org.springframework.http.HttpHeaders;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;

import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

/** Ranks an admitted candidate pool without reimplementing the merged Divide policies. */
public final class MasterRouting {
    private static final String SELECTOR = "fixture-selector";
    private static final String RULE = "fixture-rule";

    private record Endpoint(String address, String zone, boolean ready, boolean draining, String cohort) { }

    private record Request(List<Endpoint> endpoints, List<String> overloaded, String zone, String cohort,
                           String affinity, boolean strictAffinity) { }

    private MasterRouting() { }

    public static void main(final String[] args) {
        // ShenYu's process-wide memory sampler ends via its JVM shutdown hook.
        try {
            evaluate();
        } catch (RuntimeException error) {
            System.err.println("Invalid routing input or gateway setup");
            System.exit(1);
        }
        System.exit(0);
    }

    private static void evaluate() {
        final Gson json = new Gson();
        final Request request = json.fromJson(new InputStreamReader(System.in, StandardCharsets.UTF_8), Request.class);
        final Map<String, Upstream> byAddress = new HashMap<>();
        final List<Upstream> discovered = request.endpoints().stream().map(endpoint -> {
            final Upstream upstream = Upstream.builder().protocol("http://").url(endpoint.address()).weight(1)
                    .ready(endpoint.ready()).draining(endpoint.draining()).status(true).build();
            upstream.setLabels(Map.of("service", "fixture", "cohort", endpoint.cohort()));
            byAddress.put(endpoint.address(), upstream);
            return upstream;
        }).toList();
        final UpstreamCacheManager pool = UpstreamCacheManager.getInstance();
        final DivideEligibilityEvidence evidence = new DivideEligibilityEvidence("fixture");
        evidence.apply("fixture", SELECTOR, discovered, () -> pool.submit(SELECTOR, discovered));
        final List<DivideEligibilityEvidence.Row> rows = new ArrayList<>();
        if (!evidence.observe(() -> false, rows::add) || rows.size() != discovered.size()) {
            throw new IllegalStateException("eligible discovery snapshot could not be explained");
        }
        final Map<String, String> labels = request.cohort() == null ? Map.of("service", "fixture") : Map.of("cohort", request.cohort());
        final List<Upstream> healthy = pool.findUpstreamListBySelectorId(SELECTOR);
        final List<Upstream> admitted = new UpstreamRoutingContext(SELECTOR, labels)
                .filter(SELECTOR, Objects.requireNonNullElse(healthy, List.of())).stream()
                .filter(upstream -> !request.overloaded().contains(upstream.getUrl()))
                .sorted(Comparator.comparingInt(discovered::indexOf)).toList();
        final List<Upstream> withBinding = affinity(request, byAddress, admitted);
        final List<String> local = withBinding.stream().map(Upstream::getUrl).filter(address -> request.zone() != null
                && request.endpoints().stream().anyMatch(e -> e.address().equals(address) && request.zone().equals(e.zone()))).toList();
        final List<String> result = local.isEmpty() ? withBinding.stream().map(Upstream::getUrl).toList() : local;
        System.out.println("SHENYU_EVALUATED_POOL " + json.toJson(result));
    }

    private static List<Upstream> affinity(final Request request, final Map<String, Upstream> addresses, final List<Upstream> pool) {
        if (request.affinity() == null) {
            return pool;
        }
        final StickySessionAffinity sticky = new StickySessionAffinity();
        final StickySessionConfig config = new StickySessionConfig();
        config.setEnabled(true);
        config.setSecrets(List.of(UUID.randomUUID().toString()));
        config.setOnUnavailable(request.strictAffinity() ? "STRICT" : "RESELECT");
        final MockServerWebExchange writer = MockServerWebExchange.from(MockServerHttpRequest.get("/fixture"));
        sticky.writeCookie(writer, RULE, addresses.get(request.affinity()), config);
        final String cookie = writer.getResponse().getHeaders().getFirst(HttpHeaders.SET_COOKIE);
        final String value = cookie.substring(cookie.indexOf('=') + 1, cookie.indexOf(';'));
        final HttpCookie binding = new HttpCookie(sticky.cookieName(RULE, config), value);
        final MockServerWebExchange reader = MockServerWebExchange.from(MockServerHttpRequest.get("/fixture").cookie(binding));
        final StickySessionAffinity.Resolution resolved = sticky.resolve(reader, RULE, config, pool);
        if (resolved.getBound() != null) {
            return List.of(resolved.getBound());
        }
        return resolved.isBindingPresent() && sticky.isStrict(config) ? List.of() : pool;
    }
}
