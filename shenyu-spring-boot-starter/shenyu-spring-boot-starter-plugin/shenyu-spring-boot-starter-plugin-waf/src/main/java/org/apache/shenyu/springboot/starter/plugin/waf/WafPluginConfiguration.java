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

package org.apache.shenyu.springboot.starter.plugin.waf;

import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.waf.WafPlugin;
import org.apache.shenyu.plugin.waf.handler.WafPluginDataHandler;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * The type Waf plugin configuration.
 */
@Configuration
@ConditionalOnProperty(value = {"shenyu.plugins.waf.enabled"}, havingValue = "true", matchIfMissing = true)
public class WafPluginConfiguration {
    
    /**
     * Waf plugin.
     * The concrete {@link WafPlugin} return type is required: rewrite and redirect plugins
     * inject {@code ObjectProvider<PathSecurityChecker>}, and Spring predicts a not-yet-created
     * bean's type from this method's declared return type. Declaring {@code ShenyuPlugin} here
     * would hide the {@code PathSecurityChecker} contract and leave the provider empty whenever
     * those beans are created before this one.
     *
     * @return the shenyu plugin
     */
    @Bean
    public WafPlugin wafPlugin() {
        return new WafPlugin();
    }
    
    /**
     * Waf plugin data handler.
     *
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler wafPluginDataHandler() {
        return new WafPluginDataHandler();
    }
}
