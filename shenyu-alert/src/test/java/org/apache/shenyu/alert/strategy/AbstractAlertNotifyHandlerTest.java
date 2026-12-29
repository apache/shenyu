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

import org.apache.shenyu.alert.config.ThymeleafConfig;
import org.apache.shenyu.common.dto.AlarmContent;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.ResourceLock;
import org.junit.jupiter.api.parallel.Resources;
import org.springframework.context.support.StaticApplicationContext;
import org.thymeleaf.spring6.SpringTemplateEngine;
import org.thymeleaf.spring6.templateresolver.SpringResourceTemplateResolver;

import java.lang.reflect.Field;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.temporal.ChronoUnit;
import java.util.Date;
import java.util.List;
import java.util.TimeZone;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * Tests for the shared alert renderer using the DingTalk template.
 */
class AbstractAlertNotifyHandlerTest {

    @Test
    @ResourceLock(Resources.TIME_ZONE)
    void testRenderLocalTimeAndRemoveBlankLines() throws ReflectiveOperationException {
        AlarmContent alert = new AlarmContent.Builder()
                .title("Gateway <east> & west")
                .dateCreated(Date.from(Instant.parse("2026-08-21T02:15:30Z")))
                .content("Timed out\n \t\nRetrying\r\n  \r\nRecovered")
                .build();

        TimeZone original = TimeZone.getDefault();
        try {
            TimeZone.setDefault(TimeZone.getTimeZone("UTC"));
            assertRenderedAlert(alert, "2026-08-21 02:15:30");
            TimeZone.setDefault(TimeZone.getTimeZone("Asia/Shanghai"));
            assertRenderedAlert(alert, "2026-08-21 10:15:30");
        } finally {
            TimeZone.setDefault(original);
        }
    }

    private void assertRenderedAlert(final AlarmContent alert, final String expectedTime) throws ReflectiveOperationException {
        assertEquals(List.of("#### [ShenYu Alarm]",
                "   ##### **Alarm Title** : Gateway <east> & west",
                "   ##### **Alarm Time** : " + expectedTime,
                "   ##### **Alarm Content** : Timed out",
                "Retrying", "Recovered"), render(alert).lines().toList());
    }

    @Test
    void testRenderCurrentTimeWhenCreationDateIsMissing() throws ReflectiveOperationException {
        AlarmContent alert = new AlarmContent.Builder().title("Timeout").content("Retrying").build();
        LocalDateTime before = LocalDateTime.now().truncatedTo(ChronoUnit.SECONDS);
        String timeLine = render(alert).lines().toList().get(2);
        LocalDateTime after = LocalDateTime.now();

        LocalDateTime rendered = LocalDateTime.parse(timeLine, DateTimeFormatter.ofPattern("'   ##### **Alarm Time** : 'yyyy-MM-dd HH:mm:ss"));
        assertFalse(rendered.isBefore(before));
        assertFalse(rendered.isAfter(after));
    }

    private String render(final AlarmContent alert) throws ReflectiveOperationException {
        try (StaticApplicationContext context = new StaticApplicationContext()) {
            SpringResourceTemplateResolver resolver = new ThymeleafConfig().templateResolver();
            resolver.setApplicationContext(context);
            SpringTemplateEngine engine = new SpringTemplateEngine();
            engine.setTemplateResolver(resolver);
            AbstractAlertNotifyHandler handler = new DingTalkRobotAlertNotifyStrategy();
            Field field = AbstractAlertNotifyHandler.class.getDeclaredField("templateEngine");
            field.setAccessible(true);
            field.set(handler, engine);
            return handler.renderContent(alert);
        }
    }
}
