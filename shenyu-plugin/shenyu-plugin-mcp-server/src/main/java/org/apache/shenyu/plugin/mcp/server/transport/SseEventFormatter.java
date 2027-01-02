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

package org.apache.shenyu.plugin.mcp.server.transport;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.codec.ServerSentEvent;
import org.springframework.web.server.ServerWebExchange;

import java.nio.charset.StandardCharsets;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * SSE Event Formatter.
 * Handles formatting of SSE events according to the Server-Sent Events
 * specification.
 */
public final class SseEventFormatter {

    private static final Logger LOG = LoggerFactory.getLogger(SseEventFormatter.class);

    private static final Pattern LINE_BREAK_PATTERN = Pattern.compile("\\r\\n|\\r|\\n");

    private SseEventFormatter() {
    }

    /**
     * Format SSE event according to the Server-Sent Events specification.
     *
     * @param event the SSE event to format
     * @param exchange the server web exchange
     * @return the formatted event as a DataBuffer
     */
    public static DataBuffer formatEvent(final ServerSentEvent<?> event, final ServerWebExchange exchange) {
        StringBuilder sseData = new StringBuilder();

        // Add event type if present
        if (Objects.nonNull(event.event())) {
            sseData.append("event: ").append(event.event()).append('\n');
        }

        // Add event data if present
        if (Objects.nonNull(event.data())) {
            appendPrefixedLines(sseData, "data: ", String.valueOf(event.data()));
        }

        // Add event ID if present
        if (Objects.nonNull(event.id())) {
            sseData.append("id: ").append(event.id()).append('\n');
        }

        // Check the sign before conversion because negative sub-millisecond intervals truncate to zero.
        var retry = event.retry();
        if (Objects.nonNull(retry) && !retry.isNegative()) {
            sseData.append("retry: ").append(retry.toMillis()).append('\n');
        }

        // End of event
        sseData.append('\n');

        String formattedEvent = sseData.toString();
        LOG.debug("Formatted SSE event: {}", formattedEvent.trim());

        return exchange.getResponse().bufferFactory().wrap(formattedEvent.getBytes(StandardCharsets.UTF_8));
    }

    /**
     * Format SSE comment.
     *
     * @param comment the comment to format
     * @param exchange the server web exchange
     * @return the formatted comment as a DataBuffer
     */
    public static DataBuffer formatComment(final String comment, final ServerWebExchange exchange) {
        StringBuilder sseComment = new StringBuilder();
        appendPrefixedLines(sseComment, ": ", String.valueOf(comment));
        sseComment.append('\n');
        String formattedComment = sseComment.toString();
        LOG.debug("Formatted SSE comment: {}", formattedComment.trim());
        return exchange.getResponse().bufferFactory().wrap(formattedComment.getBytes(StandardCharsets.UTF_8));
    }

    private static void appendPrefixedLines(final StringBuilder builder, final String prefix, final String text) {
        for (String line : LINE_BREAK_PATTERN.split(text, -1)) {
            builder.append(prefix).append(line).append('\n');
        }
    }
}
