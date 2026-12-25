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

package org.apache.shenyu.plugin.jwt.strategy;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.spi.ExtensionLoader;

public class JwtPayloadParseStrategyFactory {

    /**
     * The handle type of the default strategy, also used when the handle type is blank.
     */
    public static final String DEFAULT_HANDLE_TYPE = "default";

    /**
     * new instance JwtPayloadParserStrategy.
     *
     * @param handleType handleType
     * @return JwtPayloadParserStrategy
     */
    public static JwtPayloadParseStrategy newInstance(final String handleType) {
        String type = handleType;
        if (StringUtils.isBlank(type)) {
            type = DEFAULT_HANDLE_TYPE;
        }
        return ExtensionLoader.getExtensionLoader(JwtPayloadParseStrategy.class).getJoin(type);
    }

}
