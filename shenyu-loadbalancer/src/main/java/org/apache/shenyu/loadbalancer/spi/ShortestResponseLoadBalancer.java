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

package org.apache.shenyu.loadbalancer.spi;

import org.apache.shenyu.loadbalancer.entity.LoadBalanceData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.spi.Join;

import java.util.List;
import java.util.Objects;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.atomic.AtomicLong;

/**
 * shortestResponse algorithm impl.
 *
 * <p>The estimate is the outstanding request count multiplied by the average elapsed time of successful
 * requests. Only the divide plugin records both halves of that product; on every other path the average
 * elapsed time stays zero, so all upstreams compare equal and the choice falls back to weight.
 *
 * <p>An upstream without a successful request yet is estimated with half of the shortest average of the others.
 * It is still preferred, but its estimate grows with its outstanding requests. With an average of zero the
 * estimate would stay zero however many requests it already has, and it would get all of them. As long as there
 * is such an upstream, the averages of the others count as at least one millisecond for the same reason.
 */
@Join
public class ShortestResponseLoadBalancer extends AbstractLoadBalancer {

    /**
     * How many times as fast as the fastest sampled upstream one without a successful request is assumed to be.
     * It has to be preferred to get its first sample soon, and this also limits its outstanding requests to
     * this multiple of those of the fastest one.
     */
    private static final int NEW_UPSTREAM_SPEED_FACTOR = 2;

    @Override
    public Upstream select(final List<Upstream> upstreamList, final LoadBalanceData data) {
        Upstream picked = super.select(upstreamList, data);
        // A single candidate returns before doSelect, so the inflight increment there is skipped
        // while Divide still releases it. Count the selection here. See #7980.
        if (Objects.nonNull(picked) && upstreamList.size() == 1) {
            picked.getInflight().incrementAndGet();
        }
        return picked;
    }

    @Override
    protected Upstream doSelect(final List<Upstream> upstreamList, final LoadBalanceData data) {
        int length = upstreamList.size();
        long shortestResponse = Long.MAX_VALUE;
        int shortestCount = 0;
        int[] shortestIndexes = new int[length];
        int[] weights = new int[length];
        long totalWeight = 0;
        int firstWeight = 0;
        boolean sameWeight = true;
        long initialAverage = initialAverageElapsed(upstreamList);
        // Without a new upstream the averages stay as recorded, so weights still decide between those below one millisecond.
        long minAverage = Math.min(1, initialAverage);

        for (int i = 0; i < upstreamList.size(); i++) {
            Upstream upstream = upstreamList.get(i);
            AtomicLong inflight = upstream.getInflight();
            // Calculate the estimated response time from the product of active connections and succeeded average elapsed time.
            long averageElapsed = upstream.getSucceeded().get() == 0 ? initialAverage : Math.max(minAverage, upstream.getSucceededAverageElapsed());
            long estimateResponse = averageElapsed * inflight.get();
            int afterWarmup = getWeight(upstream);
            weights[i] = afterWarmup;
            if (estimateResponse < shortestResponse) {
                shortestResponse = estimateResponse;
                shortestCount = 1;
                shortestIndexes[0] = i;
                totalWeight = afterWarmup;
                firstWeight = afterWarmup;
                sameWeight = true;
            } else if (estimateResponse == shortestResponse) {
                shortestIndexes[shortestCount++] = i;
                totalWeight += afterWarmup;
                if (sameWeight && i > 0
                        && afterWarmup != firstWeight) {
                    sameWeight = false;
                }
            }
        }

        if (shortestCount == 1) {
            return trackInflight(upstreamList.get(shortestIndexes[0]));
        }
        if (!sameWeight && totalWeight > 0) {
            long offsetWeight = ThreadLocalRandom.current().nextLong(totalWeight);
            for (int i = 0; i < shortestCount; i++) {
                int shortestIndex = shortestIndexes[i];
                offsetWeight -= weights[shortestIndex];
                if (offsetWeight < 0) {
                    return trackInflight(upstreamList.get(shortestIndex));
                }
            }
        }
        return trackInflight(upstreamList.get(shortestIndexes[ThreadLocalRandom.current().nextInt(shortestCount)]));
    }

    /**
     * The average elapsed time in milliseconds that is assumed for an upstream without a successful request, at least 1.
     * It is 0 if all upstreams have a successful request or none has.
     */
    private long initialAverageElapsed(final List<Upstream> upstreamList) {
        long shortestAverage = Long.MAX_VALUE;
        int sampled = 0;
        for (int i = 0; i < upstreamList.size(); i++) {
            Upstream upstream = upstreamList.get(i);
            if (upstream.getSucceeded().get() > 0) {
                shortestAverage = Math.min(shortestAverage, upstream.getSucceededAverageElapsed());
                sampled++;
            }
        }
        if (sampled == 0 || sampled == upstreamList.size()) {
            return 0;
        }
        // rounded up, so that the factor is not exceeded
        return Math.max(1, (shortestAverage + NEW_UPSTREAM_SPEED_FACTOR - 1) / NEW_UPSTREAM_SPEED_FACTOR);
    }

    private Upstream trackInflight(final Upstream upstream) {
        upstream.getInflight().incrementAndGet();
        return upstream;
    }
}
