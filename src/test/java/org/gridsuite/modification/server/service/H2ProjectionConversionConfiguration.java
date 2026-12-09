/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with
  this file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import org.aopalliance.intercept.MethodInterceptor;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.repositories.ModificationRepository.ChildModificationMetadata;
import org.springframework.aop.framework.ProxyFactory;
import org.springframework.beans.factory.config.BeanPostProcessor;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.data.jpa.repository.support.JpaRepositoryFactoryBean;
import org.springframework.data.projection.TargetAware;
import org.springframework.data.repository.core.support.RepositoryFactoryCustomizer;

import java.beans.Introspector;
import java.lang.reflect.Method;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

@Configuration(proxyBeanMethods = false)
public final class H2ProjectionConversionConfiguration {
    private H2ProjectionConversionConfiguration() {
    }

    @Bean
    static BeanPostProcessor customizeJpaRepositoryFactory() {
        RepositoryFactoryCustomizer customizer = repositoryFactory -> repositoryFactory
                .addRepositoryProxyPostProcessor((proxyFactory, repositoryInformation) -> proxyFactory
                        .addAdvice((MethodInterceptor) invocation -> adaptProjection(invocation.proceed())));

        return new BeanPostProcessor() {
            @Override
            public Object postProcessBeforeInitialization(Object bean, String beanName) {
                if (bean instanceof JpaRepositoryFactoryBean<?, ?, ?> factoryBean) {
                    factoryBean.addRepositoryFactoryCustomizer(customizer);
                }
                return bean;
            }
        };
    }

    private static Object adaptProjection(Object result) {
        if (result instanceof List<?> results) {
            List<Object> adaptedResults = new ArrayList<>(results.size());
            results.forEach(item -> adaptedResults.add(adaptProjection(item)));
            return adaptedResults;
        }
        if (!(result instanceof ChildModificationMetadata projection)
                || !(result instanceof TargetAware targetAware)
                || !(targetAware.getTarget() instanceof Map<?, ?> target)) {
            return result;
        }

        ProxyFactory projectionProxy = new ProxyFactory(projection);
        projectionProxy.setInterfaces(ChildModificationMetadata.class);
        projectionProxy.addAdvice((MethodInterceptor) invocation -> {
            Method method = invocation.getMethod();
            if (method.getName().equals("toModificationEntity") && method.getParameterCount() == 0) {
                return new ModificationEntity(
                        projection.getId(),
                        projection.getName(),
                        projection.getType(),
                        instantValue(target.get("date")),
                        projection.getStashed(),
                        projection.getActivated(),
                        projection.getMessageType(),
                        projection.getMessageValues(),
                        projection.getDescription());
            }
            String property = propertyName(method);
            if (property != null && method.getReturnType() == Instant.class) {
                return instantValue(target.get(property));
            }
            return invocation.proceed();
        });
        return projectionProxy.getProxy();
    }

    private static Instant instantValue(Object value) {
        return switch (value) {
            case OffsetDateTime offsetDateTime -> offsetDateTime.toInstant();
            case Instant instant -> instant;
            case null -> null;
            default -> (Instant) value;
        };
    }

    private static String propertyName(Method method) {
        String name = method.getName();
        return name.startsWith("get") && method.getParameterCount() == 0 && name.length() > 3
                ? Introspector.decapitalize(name.substring(3))
                : null;
    }
}
