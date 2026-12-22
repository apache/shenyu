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

package org.apache.shenyu.springboot.starter.plugin.rewrite;

import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.security.PathSecurityChecker;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.rewrite.RewritePlugin;
import org.apache.shenyu.plugin.rewrite.handler.RewritePluginDataHandler;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * The type Rewrite plugin configuration.
 */
@Configuration
@ConditionalOnProperty(value = {"shenyu.plugins.rewrite.enabled"}, havingValue = "true", matchIfMissing = true)
public class RewritePluginConfiguration {

    /**
     * Rewrite plugin.
     *
     * @param pathSecurityCheckers the path security checkers
     * @return the shenyu plugin
     */
    @Bean
    public ShenyuPlugin rewritePlugin(final ObjectProvider<PathSecurityChecker> pathSecurityCheckers) {
        return new RewritePlugin(pathSecurityCheckers.orderedStream().toList());
    }

    /**
     * Rewrite plugin data handler.
     *
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler rewritePluginDataHandler() {
        return new RewritePluginDataHandler();
    }
}
