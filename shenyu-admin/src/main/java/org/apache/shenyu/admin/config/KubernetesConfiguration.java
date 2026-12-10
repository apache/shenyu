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

package org.apache.shenyu.admin.config;

import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.util.Config;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.Locale;
import java.util.Objects;

@Configuration
public class KubernetesConfiguration {

    private static final String CONTROLLER_PROPERTY = "shenyu.k8s.scale.controller";

    private static final String ENABLED_PROPERTY = "shenyu.k8s.scale.enabled";

    private final Logger logger = LoggerFactory.getLogger(KubernetesConfiguration.class);

    /**
     * kubernetes deployment properties. Registered as a conditional bean rather
     * than through {@code @EnableConfigurationProperties}, so a user-supplied
     * {@link DeploymentProperties} bean cleanly wins instead of competing with the
     * one registered here for the {@code apiClient} argument (#7912). The prefix
     * comes from {@link DeploymentProperties} itself: repeating it on this method
     * is a duplicate definition the configuration processor rejects at compile time.
     *
     * @return the deployment properties bound from {@code shenyu.k8s.deployment}
     */
    @Bean
    @ConditionalOnMissingBean
    public DeploymentProperties deploymentProperties() {
        return new DeploymentProperties();
    }

    /**
     * kubernetes apiClient.
     *
     * @param deploymentProperties deploymentProperties
     * @param scalePropertiesProvider optional scale properties
     * @param environment Spring environment
     * @return AppsV1Api, or {@code null} when ownership is not ADMIN or client creation fails
     */
    @Bean
    @ConditionalOnMissingBean(AppsV1Api.class)
    public AppsV1Api apiClient(final DeploymentProperties deploymentProperties,
                               final ObjectProvider<ScaleProperties> scalePropertiesProvider,
                               final Environment environment) {
        ScaleControllerMode mode = resolveControllerMode(scalePropertiesProvider.getIfAvailable(), environment);
        if (mode != ScaleControllerMode.ADMIN) {
            logger.info("Kubernetes scaling controller mode is {}; skipping Admin AppsV1Api creation", mode);
            return null;
        }
        try {
            ApiClient client = Config.fromToken(
                    deploymentProperties.getApiServer(),
                    deploymentProperties.getToken(),
                    // verify the api server certificate against the configured CA
                    true
            );
            try (InputStream caCertStream = Files.newInputStream(Paths.get(deploymentProperties.getCaCertPath()))) {
                // the api client keeps the stream and reads it when it builds the
                // http client, so hand it a re-readable copy instead of a closed file
                client.setSslCaCert(new ByteArrayInputStream(caCertStream.readAllBytes()));
            }
            return new AppsV1Api(client);

        } catch (IOException | RuntimeException e) {
            // an unreachable cluster or an unusable CA must not stop Admin from
            // starting: the scaler degrades to a logged no-op without a client
            logger.error("kubernetes apiClient create error", e);
        }
        return null;
    }

    /**
     * kubernetes coreV1Api derived from {@link AppsV1Api} client configuration.
     *
     * @param appsV1ApiProvider optional AppsV1Api bean provider
     * @return CoreV1Api, or {@code null} when AppsV1Api is unavailable
     */
    @Bean
    @ConditionalOnMissingBean(CoreV1Api.class)
    public CoreV1Api coreV1Api(final ObjectProvider<AppsV1Api> appsV1ApiProvider) {
        AppsV1Api appsV1Api = appsV1ApiProvider.getIfAvailable();
        if (Objects.isNull(appsV1Api) || Objects.isNull(appsV1Api.getApiClient())) {
            return null;
        }
        return new CoreV1Api(appsV1Api.getApiClient());
    }

    private ScaleControllerMode resolveControllerMode(final ScaleProperties scaleProperties,
                                                      final Environment environment) {
        if (Objects.nonNull(scaleProperties)) {
            return scaleProperties.resolveControllerMode();
        }
        String raw = environment.getProperty(CONTROLLER_PROPERTY);
        if (StringUtils.isBlank(raw)) {
            boolean enabled = Boolean.TRUE.equals(environment.getProperty(ENABLED_PROPERTY, Boolean.class, Boolean.FALSE));
            return enabled ? ScaleControllerMode.ADMIN : ScaleControllerMode.DISABLED;
        }
        try {
            return ScaleControllerMode.valueOf(raw.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException ex) {
            logger.warn("Invalid {} value '{}'; disabling Admin AppsV1Api client", CONTROLLER_PROPERTY, raw);
            return ScaleControllerMode.DISABLED;
        }
    }

}
