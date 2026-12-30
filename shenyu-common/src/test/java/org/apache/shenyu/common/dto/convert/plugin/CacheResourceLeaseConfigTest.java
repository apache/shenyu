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

package org.apache.shenyu.common.dto.convert.plugin;

import org.apache.shenyu.common.config.contract.ConfigurationContractRegistry;
import org.apache.shenyu.common.config.contract.ConfigurationScope;
import org.apache.shenyu.common.config.contract.ConfigurationValidation;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CacheResourceLeaseConfigTest {

    private static final String LEASE = """
            "resourceLease":{"securityScope":"east","credentialVersion":"v1"}
            """.trim();

    @Test
    void preservesLegacyConfigurations() {
        assertNull(CacheResourceLeaseConfig.parse(null));
        assertNull(CacheResourceLeaseConfig.parse(" "));
        assertNull(CacheResourceLeaseConfig.parse("{cacheType:'memory',customOption:123}"));
        assertNull(CacheResourceLeaseConfig.parse("{\"cacheType\":\"redis\",\"url\":\"localhost\"}"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"0", "-1", "3000000000", "1500.5", "null", "\"3000\"", "\"soon\"", "{}"})
    void rejectsAnUnusableReadTimeoutOfALegacyCache(final String readTimeoutMillis) {
        String source = "{\"cacheType\":\"memory\",\"password\":\"hidden\",\"readTimeoutMillis\":" + readTimeoutMillis + "}";
        IllegalArgumentException invalid = assertThrows(IllegalArgumentException.class, () -> CacheResourceLeaseConfig.parse(source));
        assertEquals("The readTimeoutMillis of the cache plugin must be a positive integer", invalid.getMessage());
        ConfigurationValidation validation = ConfigurationContractRegistry.shared().validate("cache", ConfigurationScope.PLUGIN, "1", source);
        assertEquals(ConfigurationValidation.Status.INVALID, validation.status());
        assertEquals("readTimeoutMillis", validation.violations().get(0).path());
    }

    @Test
    void acceptsAPositiveReadTimeoutOfALegacyCache() {
        String source = "{\"cacheType\":\"memory\",\"readTimeoutMillis\":1500}";
        assertNull(CacheResourceLeaseConfig.parse(source));
        assertEquals(ConfigurationValidation.Status.VALID, validate(source));
    }

    @Test
    void parsesRedisTopologyAndExplicitRevocation() {
        String source = "{\"cacheType\":\"redis\",\"mode\":\"sentinel\",\"master\":\"primary\",\"url\":\"[::1]:26379;other:26379\"," + LEASE + "}";
        CacheResourceLeaseConfig config = CacheResourceLeaseConfig.parse(source);
        assertEquals("east", config.getSecurityScope());
        assertEquals("v1", config.getCredentialVersion());
        assertFalse(config.isRevokePrevious());
        assertTrue(CacheResourceLeaseConfig.parse(source.replace("\"v1\"", "\"v1\",\"revokePrevious\":true")).isRevokePrevious());
        assertEquals("east", CacheResourceLeaseConfig.parse(source.replace("\"mode\"", "\"readTimeoutMillis\":1500,\"mode\"")).getSecurityScope());
        assertEquals(ConfigurationValidation.Status.VALID, validate(source));
    }

    @ParameterizedTest
    @ValueSource(strings = {"\"tls\":true", "\"ssl\":false", "\"url\":\"redis://secret@host:1234\"", "\"url\":\"rediss://host:1234\"",
        "\"url\":\"host:70000\"", "\"url\":\"one;two\"", "\"mode\":\"unsupported\"", "\"mode\":\"sentinel\"", "\"unknownField\":1",
        "\"readTimeoutMillis\":0", "\"readTimeoutMillis\":3000000000", "\"readTimeoutMillis\":\"3000\"",
        "\"password\":{}", "\"mode\":null", "\"maxActive\":\"8\"", "\"singleFlightEnabled\":1", "\"url\":123"})
    void rejectsUnsupportedTransportOrAmbiguousRedisFields(final String setting) {
        String prefix = setting.startsWith("\"url\"") ? "" : "\"url\":\"host\",";
        String json = "{\"cacheType\":\"redis\"," + prefix + setting + "," + LEASE + "}";
        assertRejected(json);
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "{}", "{\"securityScope\":\"tenant\"}", "{\"securityScope\":\"\",\"credentialVersion\":\"none\"}",
        "{\"securityScope\":\"tenant\",\"credentialVersion\":0}", "{\"securityScope\":\"a\",\"securityScope\":\"b\",\"credentialVersion\":\"none\"}",
        "{\"securityScope\":\"a\",\"credentialVersion\":\"none\",\"revokePrevious\":\"true\"}",
        "{\"securityScope\":\"a\",\"credentialVersion\":\"none\",\"password\":\"hidden\"}"})
    void rejectsMalformedLeaseSettingsWithoutEchoingSecrets(final String block) {
        assertRejected("{\"cacheType\":\"redis\",\"password\":\"hidden\",\"url\":\"host\",\"resourceLease\":" + block + "}");
    }

    private void assertRejected(final String source) {
        IllegalArgumentException invalid = assertThrows(IllegalArgumentException.class, () -> CacheResourceLeaseConfig.parse(source));
        assertEquals("Invalid Redis cache resource lease configuration", invalid.getMessage());
        assertNull(invalid.getCause());
        assertEquals(ConfigurationValidation.Status.INVALID, validate(source));
    }

    private ConfigurationValidation.Status validate(final String source) {
        return ConfigurationContractRegistry.shared().validate("cache", ConfigurationScope.PLUGIN, "1", source).status();
    }
}
