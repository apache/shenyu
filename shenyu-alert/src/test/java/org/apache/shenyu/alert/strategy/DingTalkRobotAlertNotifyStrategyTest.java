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

package org.apache.shenyu.alert.strategy;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.alert.exception.AlertNoticeException;
import org.apache.shenyu.alert.model.AlertReceiverDTO;
import org.apache.shenyu.common.dto.AlarmContent;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpEntity;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.web.client.RestClientException;
import org.springframework.web.client.RestTemplate;
import org.thymeleaf.TemplateEngine;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.when;

/**
 * Tests for DingTalk webhook responses.
 */
@ExtendWith(MockitoExtension.class)
class DingTalkRobotAlertNotifyStrategyTest {

    @Mock
    private RestTemplate restTemplate;

    @Mock
    private TemplateEngine templateEngine;

    @InjectMocks
    private DingTalkRobotAlertNotifyStrategy strategy;

    @ParameterizedTest
    @ValueSource(strings = {"{\"code\":0,\"msg\":\"ok\"}", "{\"errcode\":null}", "null"})
    void rejectsMalformedResponse(final String json) throws Exception {
        respondWith(json);

        final AlertNoticeException failure = assertThrows(AlertNoticeException.class, this::send);
        assertTrue(failure.getMessage().contains("Malformed DingTalk webhook response"));
        assertInstanceOf(IllegalStateException.class, failure.getCause());
    }

    @Test
    void acceptsZeroErrorCode() throws Exception {
        respondWith("{\"errcode\":0,\"errmsg\":\"ok\"}");

        assertDoesNotThrow(this::send);
    }

    @Test
    void rejectsNonZeroErrorCode() throws Exception {
        respondWith("{\"errcode\":1,\"errmsg\":\"rejected\"}");

        final AlertNoticeException failure = assertThrows(AlertNoticeException.class, this::send);
        assertTrue(failure.getMessage().contains("rejected"));
    }

    @Test
    void reportsHttpFailureBeforeReadingTheBody() {
        when(restTemplate.postForEntity(anyString(), any(HttpEntity.class), eq(CommonRobotNotifyResp.class)))
                .thenReturn(ResponseEntity.status(HttpStatus.BAD_GATEWAY).build());

        final AlertNoticeException failure = assertThrows(AlertNoticeException.class, this::send);
        assertTrue(failure.getMessage().contains(HttpStatus.BAD_GATEWAY.toString()));
    }

    @Test
    void retainsRestClientFailure() {
        final RestClientException cause = new RestClientException("Cannot read response");
        when(restTemplate.postForEntity(anyString(), any(HttpEntity.class), eq(CommonRobotNotifyResp.class))).thenThrow(cause);

        final AlertNoticeException failure = assertThrows(AlertNoticeException.class, this::send);
        assertSame(cause, failure.getCause());
    }

    private void respondWith(final String json) throws Exception {
        final CommonRobotNotifyResp body = new ObjectMapper().readValue(json, CommonRobotNotifyResp.class);
        when(restTemplate.postForEntity(anyString(), any(HttpEntity.class), eq(CommonRobotNotifyResp.class))).thenReturn(ResponseEntity.ok(body));
    }

    private void send() {
        strategy.send(new AlertReceiverDTO(), new AlarmContent.Builder().build());
    }
}
