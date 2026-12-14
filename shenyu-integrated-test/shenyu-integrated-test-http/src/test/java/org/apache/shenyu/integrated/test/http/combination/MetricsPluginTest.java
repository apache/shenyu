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

package org.apache.shenyu.integrated.test.http.combination;

import org.apache.shenyu.integrated.test.http.helper.Await;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.time.Duration;
import java.util.HashMap;
import java.util.Map;

public final class MetricsPluginTest extends AbstractPluginDataInit {

    @Test
    public void testPass() {
        Map<String, Object> headers = new HashMap<>();
        // Prometheus scrapes the gateway on an interval, so a target that was not scraped yet is
        // reported as down. A fixed sleep assumes a machine that is fast enough, and fails on a
        // loaded one.
        Await.untilTrue(() -> {
            try {
                final String targets = HttpHelper.INSTANCE.getHttpService("http://localhost:9090/api/v1/targets", headers, String.class);
                return !targets.contains("down");
            } catch (IOException e) {
                return false;
            }
        }, Duration.ofSeconds(120));
    }

}
