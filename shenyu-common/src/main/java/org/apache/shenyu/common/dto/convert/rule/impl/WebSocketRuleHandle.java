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

package org.apache.shenyu.common.dto.convert.rule.impl;

import org.apache.shenyu.common.dto.convert.rule.RuleHandle;
import org.apache.shenyu.common.enums.LoadBalanceEnum;

import java.time.Duration;
import java.util.Objects;

/**
 * The type WebSocket rule handle.
 */
public class WebSocketRuleHandle implements RuleHandle {

    /**
     * Upper bound of the upstream handshake deadline; Admin rejects larger values so
     * the gateway never converts an unbounded millisecond value into nanos.
     */
    public static final long MAX_TIMEOUT_MILLIS = Duration.ofMinutes(10).toMillis();

    /**
     * Upper bound of the established session idle limit; Admin rejects larger values.
     */
    public static final long MAX_IDLE_TIMEOUT_MILLIS = Duration.ofHours(24).toMillis();

    /**
     * loadBalance.
     * {@linkplain LoadBalanceEnum}
     */
    private String loadBalance = LoadBalanceEnum.RANDOM.getName();

    /**
     * http retry.
     */
    private int retry;

    /**
     * Upstream handshake deadline in milliseconds. Zero disables the deadline, which is
     * also the default: the deadline is opt-in, so a rule that never configured a
     * timeout keeps its previous behavior (#8474). A stored positive value enables it
     * up to {@link #MAX_TIMEOUT_MILLIS}.
     */
    private long timeout;

    /**
     * Optional limit on how long an established session may stay idle, in milliseconds,
     * up to {@link #MAX_IDLE_TIMEOUT_MILLIS}. Zero disables idle expiry; the default
     * keeps long-lived idle sessions working.
     */
    private long idleTimeout;
    
    /**
     * New default instance web socket rule handle.
     *
     * @return the web socket rule handle
     */
    public static WebSocketRuleHandle newDefaultInstance() {
        return new WebSocketRuleHandle();
    }
    
    /**
     * get loadBalance.
     *
     * @return loadBalance load balance
     */
    public String getLoadBalance() {
        return loadBalance;
    }
    
    /**
     * set loadBalance.
     *
     * @param loadBalance loadBalance
     */
    public void setLoadBalance(final String loadBalance) {
        this.loadBalance = loadBalance;
    }
    
    /**
     * get retry.
     *
     * @return retry retry
     */
    public int getRetry() {
        return retry;
    }
    
    /**
     * set retry.
     *
     * @param retry retry
     */
    public void setRetry(final int retry) {
        this.retry = retry;
    }
    
    /**
     * get timeout.
     *
     * @return timeout timeout
     */
    public long getTimeout() {
        return timeout;
    }
    
    /**
     * set timeout.
     *
     * @param timeout timeout
     */
    public void setTimeout(final long timeout) {
        this.timeout = timeout;
    }

    /**
     * get idleTimeout.
     *
     * @return idleTimeout idle timeout in milliseconds
     */
    public long getIdleTimeout() {
        return idleTimeout;
    }

    /**
     * set idleTimeout.
     *
     * @param idleTimeout idle timeout in milliseconds
     */
    public void setIdleTimeout(final long idleTimeout) {
        this.idleTimeout = idleTimeout;
    }
    
    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        WebSocketRuleHandle that = (WebSocketRuleHandle) o;
        return retry == that.retry && timeout == that.timeout && idleTimeout == that.idleTimeout
                && Objects.equals(loadBalance, that.loadBalance);
    }

    @Override
    public int hashCode() {
        return Objects.hash(loadBalance, retry, timeout, idleTimeout);
    }

    @Override
    public String toString() {
        return "WebSocketRuleHandle{"
                + "loadBalance='"
                + loadBalance
                + '\''
                + ", retry="
                + retry
                + ", timeout="
                + timeout
                + ", idleTimeout="
                + idleTimeout
                + '}';
    }
}
