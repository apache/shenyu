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

package org.apache.shenyu.client.springmvc.init;

import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.client.core.client.AbstractContextRefreshedEventListener;
import org.apache.shenyu.client.core.constant.ShenyuClientConstants;
import org.apache.shenyu.client.core.utils.PortUtils;
import org.apache.shenyu.client.springmvc.annotation.ShenyuSpringMvcClient;
import org.apache.shenyu.common.enums.ApiHttpMethodEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.PathUtils;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.dto.ApiDocRegisterDTO;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.javatuples.Sextet;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationContext;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.core.annotation.AnnotationUtils;
import org.springframework.core.env.Environment;
import org.springframework.lang.NonNull;
import org.springframework.lang.Nullable;
import org.springframework.stereotype.Controller;
import org.springframework.util.ReflectionUtils;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestMethod;
import org.springframework.web.util.UriComponentsBuilder;

import java.lang.annotation.Annotation;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * The type Shenyu spring mvc client event listener.
 */
public class SpringMvcClientEventListener extends AbstractContextRefreshedEventListener<Object, ShenyuSpringMvcClient> {

    private static final Logger LOG = LoggerFactory.getLogger(SpringMvcClientEventListener.class);

    private static final String PLACEHOLDER_PREFIX = "${";

    private final List<Class<? extends Annotation>> mappingAnnotation = new ArrayList<>(3);

    private final Boolean isFull;

    private final String protocol;

    private final boolean addPrefixed;

    private final Environment env;

    /**
     * Instantiates a new context refreshed event listener.
     *
     * @param clientConfig                   the shenyu client config
     * @param shenyuClientRegisterRepository the shenyuClientRegisterRepository
     * @param env                            the env
     */
    public SpringMvcClientEventListener(final ShenyuClientConfig clientConfig,
                                        final ShenyuClientRegisterRepository shenyuClientRegisterRepository,
                                        final Environment env) {
        super(clientConfig, shenyuClientRegisterRepository);
        this.env = env;
        Properties props = clientConfig.getClient().get(getClientName()).getProps();
        this.isFull = Boolean.parseBoolean(props.getProperty(ShenyuClientConstants.IS_FULL, Boolean.FALSE.toString()));
        this.protocol = props.getProperty(ShenyuClientConstants.PROTOCOL, ShenyuClientConstants.HTTP);
        this.addPrefixed = Boolean.parseBoolean(props.getProperty(ShenyuClientConstants.ADD_PREFIXED,
                Boolean.FALSE.toString()));
        mappingAnnotation.add(ShenyuSpringMvcClient.class);
        mappingAnnotation.add(RequestMapping.class);
    }

    @Override
    protected Sextet<String[], String, String, ApiHttpMethodEnum[], RpcTypeEnum, String> buildApiDocSextet(final Method method, final Annotation annotation, final Map<String, Object> beans) {
        RequestMapping requestMapping = AnnotatedElementUtils.findMergedAnnotation(method, RequestMapping.class);
        String produce = requestMapping.produces().length == 0 ? ShenyuClientConstants.MEDIA_TYPE_ALL_VALUE : String.join(",", requestMapping.produces());
        String consume = requestMapping.consumes().length == 0 ? ShenyuClientConstants.MEDIA_TYPE_ALL_VALUE : String.join(",", requestMapping.consumes());
        String[] values = Arrays.stream(requestMapping.value()).map(this::resolvePlaceholders).toArray(String[]::new);
        RequestMethod[] requestMethods = requestMapping.method();
        if (requestMethods.length == 0) {
            requestMethods = RequestMethod.values();
        }
        List<ApiHttpMethodEnum> collect = Stream.of(requestMethods).map(item -> ApiHttpMethodEnum.of(item.name())).collect(Collectors.toList());
        ApiHttpMethodEnum[] apiHttpMethodEnums = collect.toArray(new ApiHttpMethodEnum[]{});
        String version = "v0.01";
        return Sextet.with(values, consume, produce, apiHttpMethodEnums, RpcTypeEnum.HTTP, version);
    }

    @Override
    protected Map<String, Object> getBeans(final ApplicationContext context) {
        // Filter out
        if (Boolean.TRUE.equals(isFull)) {
            if (!markRegistered()) {
                return Collections.emptyMap();
            }
            LOG.info("init spring mvc client success with isFull mode");
            List<String> namespaceIds = super.getNamespace();
            namespaceIds.forEach(namespaceId -> {
                getPublisher().publishEvent(MetaDataRegisterDTO.builder()
                        .contextPath(getContextPath())
                        .addPrefixed(addPrefixed)
                        .appName(getAppName())
                        .host(getHost())
                        .path(UriComponentsBuilder.fromUriString(PathUtils.decoratorPathWithSlash(getContextPath()) + EVERY_PATH).build().encode().toUriString())
                        .rpcType(RpcTypeEnum.HTTP.getName())
                        .enabled(true)
                        .ruleName(getContextPath())
                        .namespaceId(namespaceId)
                        .build());
                
                publishUriRegisterIfDiscoveryLocal(context, namespaceId);
            });
            return Collections.emptyMap();
        }
        return context.getBeansWithAnnotation(Controller.class);
    }

    @Override
    protected URIRegisterDTO buildURIRegisterDTO(final ApplicationContext context,
                                                 final Map<String, Object> beans,
                                                 final String namespaceId) {
        try {
            return URIRegisterDTO.builder()
                    .contextPath(getContextPath())
                    .appName(getAppName())
                    .protocol(protocol)
                    .host(super.getHost())
                    .port(Integer.valueOf(getPort()))
                    .rpcType(RpcTypeEnum.HTTP.getName())
                    .eventType(EventType.REGISTER)
                    .namespaceId(namespaceId)
                    .build();
        } catch (ShenyuException e) {
            throw new ShenyuException(e.getMessage() + "please config ${shenyu.client.http.props.port} in xml/yml !");
        }
    }
    
    @Override
    protected String getClientName() {
        return RpcTypeEnum.HTTP.getName();
    }
    
    @Override
    protected void handle(final String beanName, final Object bean) {
        Class<?> clazz = getCorrectedClass(bean);
        final ShenyuSpringMvcClient beanShenyuClient = AnnotatedElementUtils.findMergedAnnotation(clazz, getAnnotationType());
        final List<String> superPaths = buildApiSuperPaths(clazz, beanShenyuClient);
        final Method[] methods = ReflectionUtils.getUniqueDeclaredMethods(clazz);
        for (String superPath : superPaths) {
            if (Objects.nonNull(beanShenyuClient) && superPath.contains("*")) {
                handleClass(clazz, bean, beanShenyuClient, superPath);
                continue;
            }
            for (Method method : methods) {
                handleMethod(bean, clazz, beanShenyuClient, method, superPath);
            }
        }
    }

    @Override
    protected String buildApiSuperPath(final Class<?> clazz, @Nullable final ShenyuSpringMvcClient beanShenyuClient) {
        List<String> paths = buildApiSuperPaths(clazz, beanShenyuClient);
        return paths.isEmpty() ? formatPath(buildRootPath()) : paths.get(0);
    }

    @Override
    protected List<String> buildApiSuperPaths(final Class<?> clazz, @Nullable final ShenyuSpringMvcClient beanShenyuClient) {
        final String rootPath = buildRootPath();
        if (Objects.nonNull(beanShenyuClient) && ArrayUtils.isNotEmpty(beanShenyuClient.path())) {
            List<String> paths = Arrays.stream(beanShenyuClient.path())
                    .map(this::resolvePlaceholders)
                    .filter(StringUtils::isNotBlank)
                    .map(p -> formatPath(String.format("%s/%s", rootPath, p)))
                    .collect(Collectors.toList());
            if (!paths.isEmpty()) {
                return paths;
            }
        }
        RequestMapping requestMapping = AnnotationUtils.findAnnotation(clazz, RequestMapping.class);
        if (Objects.nonNull(requestMapping) && ArrayUtils.isNotEmpty(requestMapping.path())) {
            List<String> paths = Arrays.stream(requestMapping.path())
                    .map(this::resolvePlaceholders)
                    .filter(StringUtils::isNotBlank)
                    .map(p -> formatPath(String.format("%s/%s", rootPath, p)))
                    .collect(Collectors.toList());
            if (!paths.isEmpty()) {
                return paths;
            }
        }
        return Collections.singletonList(formatPath(rootPath));
    }

    private String buildRootPath() {
        final String servletPath = Optional.ofNullable(this.env.getProperty("spring.mvc.servlet.path")).orElse("");
        final String servletContextPath = Optional.ofNullable(this.env.getProperty("server.servlet.context-path")).orElse("");
        return String.format("/%s/%s/", servletContextPath, servletPath);
    }

    @Override
    protected Class<ShenyuSpringMvcClient> getAnnotationType() {
        return ShenyuSpringMvcClient.class;
    }

    @Override
    protected void handleMethod(final Object bean, final Class<?> clazz,
                                @Nullable final ShenyuSpringMvcClient beanShenyuClient,
                                final Method method, final String superPath) {
        final RequestMapping requestMapping = AnnotatedElementUtils.findMergedAnnotation(method, RequestMapping.class);
        ShenyuSpringMvcClient methodShenyuClient = AnnotatedElementUtils.findMergedAnnotation(method, ShenyuSpringMvcClient.class);
        final boolean hasMethodAnnotation = Objects.nonNull(methodShenyuClient);
        methodShenyuClient = hasMethodAnnotation ? methodShenyuClient : beanShenyuClient;
        // the result of ReflectionUtils#getUniqueDeclaredMethods contains method such as hashCode, wait, toSting
        // add Objects.nonNull(requestMapping) to make sure not register wrong method
        if (Objects.nonNull(methodShenyuClient) && Objects.nonNull(requestMapping)) {
            // register every method-level alias (native and ShenYu) under the current class super path
            final List<String> apiPaths = (hasMethodAnnotation
                    ? buildApiPaths(method, superPath, methodShenyuClient)
                    : buildApiPathsFromRequestMapping(method, superPath))
                    .stream().distinct().collect(Collectors.toList());
            for (String namespaceId : super.getNamespace()) {
                for (String apiPath : apiPaths) {
                    final MetaDataRegisterDTO metaData = buildMetaDataDTO(bean, methodShenyuClient,
                            apiPath, clazz, method, namespaceId);
                    getPublisher().publishEvent(metaData);
                    getMetaDataMap().put(method, metaData);
                }
            }
        }
    }

    @Override
    protected String buildApiPath(final Method method, final String superPath,
                                  @NonNull final ShenyuSpringMvcClient methodShenyuClient) {
        return buildApiPaths(method, superPath, methodShenyuClient).get(0);
    }

    /**
     * Builds every effective api path alias for the method under the given super path, honouring an
     * explicit {@link ShenyuSpringMvcClient} override first and falling back to the native mapping array.
     *
     * @param method              the method
     * @param superPath           the class-level super path
     * @param methodShenyuClient  the effective ShenYu annotation
     * @return all effective api paths, never empty
     */
    protected List<String> buildApiPaths(final Method method, final String superPath,
                                         @NonNull final ShenyuSpringMvcClient methodShenyuClient) {
        final String contextPath = getContextPath();
        final List<String> annotationPaths = distinctNonBlank(methodShenyuClient.path());
        if (!annotationPaths.isEmpty()) {
            return joinAll(contextPath, superPath, annotationPaths);
        }
        final List<String> nativePaths = getPathListByMethod(method);
        if (!nativePaths.isEmpty()) {
            return joinAll(contextPath, superPath, nativePaths);
        }
        return Collections.singletonList(pathJoin(contextPath, superPath));
    }

    String buildApiPathFromRequestMapping(final Method method, final String superPath) {
        return buildApiPathsFromRequestMapping(method, superPath).get(0);
    }

    /**
     * Builds every effective api path alias for the method from its native mapping array under the given super path.
     *
     * @param method    the method
     * @param superPath the class-level super path
     * @return all effective api paths, never empty
     */
    protected List<String> buildApiPathsFromRequestMapping(final Method method, final String superPath) {
        final String contextPath = getContextPath();
        final List<String> nativePaths = getPathListByMethod(method);
        if (!nativePaths.isEmpty()) {
            return joinAll(contextPath, superPath, nativePaths);
        }
        return Collections.singletonList(pathJoin(contextPath, superPath));
    }

    private List<String> joinAll(final String contextPath, final String superPath, final List<String> paths) {
        return paths.stream()
                .map(path -> pathJoin(contextPath, superPath, path))
                .collect(Collectors.toList());
    }

    private String resolvePlaceholders(final String path) {
        // Spring MVC maps the resolved path, so the gateway has to register that one too
        if (!path.contains(PLACEHOLDER_PREFIX)) {
            return path;
        }
        try {
            return env.resolveRequiredPlaceholders(path);
        } catch (IllegalArgumentException e) {
            LOG.warn("The path '{}' is registered with an unresolved placeholder and will not match any request: {}", path, e.getMessage());
            return env.resolvePlaceholders(path);
        }
    }

    private String formatPath(final String path) {
        return path.replaceAll("/+", "/").replaceFirst("/$", "");
    }

    private List<String> getPathListByMethod(@NonNull final Method method) {
        for (Class<? extends Annotation> mapping : mappingAnnotation) {
            final List<String> paths = getPathListByAnnotation(AnnotatedElementUtils.findMergedAnnotation(method, mapping));
            if (!paths.isEmpty()) {
                return paths;
            }
        }
        return Collections.emptyList();
    }

    private List<String> getPathListByAnnotation(@Nullable final Annotation annotation) {
        if (Objects.isNull(annotation)) {
            return Collections.emptyList();
        }
        final Object value = AnnotationUtils.getValue(annotation, "value");
        if (value instanceof String && StringUtils.isNotBlank((String) value)) {
            return Collections.singletonList(resolvePlaceholders((String) value));
        }
        if (value instanceof String[]) {
            return distinctNonBlank((String[]) value);
        }
        return Collections.emptyList();
    }

    private List<String> distinctNonBlank(final String[] paths) {
        if (ArrayUtils.isEmpty(paths)) {
            return Collections.emptyList();
        }
        return Arrays.stream(paths)
                .map(this::resolvePlaceholders)
                .filter(StringUtils::isNotBlank)
                .distinct()
                .collect(Collectors.toList());
    }

    @Override
    protected MetaDataRegisterDTO buildMetaDataDTO(final Object bean,
                                                   @NonNull final ShenyuSpringMvcClient shenyuClient,
                                                   final String path, final Class<?> clazz,
                                                   final Method method,
                                                   final String namespaceId) {
        return MetaDataRegisterDTO.builder()
                .contextPath(getContextPath())
                .addPrefixed(addPrefixed)
                .appName(getAppName())
                .host(getHost())
                .serviceName(clazz.getName())
                .methodName(Optional.ofNullable(method).map(Method::getName).orElse(null))
                .path(UriComponentsBuilder.fromUriString(path).build().encode().toUriString())
                .pathDesc(shenyuClient.desc())
                .parameterTypes(Optional.ofNullable(method)
                        .map(m -> Arrays.stream(m.getParameterTypes())
                                .map(Class::getName)
                                .collect(Collectors.joining(","))
                        ).orElse(null))
                .rpcType(RpcTypeEnum.HTTP.getName())
                .enabled(shenyuClient.enabled())
                .ruleName(StringUtils.defaultIfBlank(shenyuClient.ruleName(), path))
                .registerMetaData(shenyuClient.registerMetaData())
                .namespaceId(namespaceId)
                .build();
    }

    @Override
    protected ApiDocRegisterDTO.ApiExt customApiDocExt(final ApiDocRegisterDTO.ApiExt ext) {
        ext.setProtocol(protocol);
        ext.setAddPrefixed(addPrefixed);
        return ext;
    }

    @Override
    public String getPort() {
        final int port = Integer.parseInt(Optional.ofNullable(super.getPort()).orElse("-1"));
        final int mergedPort = port <= 0 ? PortUtils.findPort(getContext().getAutowireCapableBeanFactory()) : port;
        return String.valueOf(mergedPort);
    }
}
