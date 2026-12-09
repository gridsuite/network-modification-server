/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with
  this file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import jakarta.persistence.EntityManager;
import org.aopalliance.intercept.MethodInterceptor;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.beans.factory.config.BeanDefinition;
import org.springframework.beans.factory.support.AbstractBeanDefinition;
import org.springframework.beans.factory.support.BeanDefinitionRegistry;
import org.springframework.beans.factory.support.BeanDefinitionRegistryPostProcessor;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.convert.ConversionService;
import org.springframework.core.convert.support.DefaultConversionService;
import org.springframework.data.jpa.projection.CollectionAwareProjectionFactory;
import org.springframework.data.jpa.repository.support.JpaRepositoryFactory;
import org.springframework.data.jpa.repository.support.JpaRepositoryFactoryBean;
import org.springframework.data.repository.Repository;
import org.springframework.data.repository.core.support.RepositoryFactorySupport;

import java.time.Instant;
import java.time.OffsetDateTime;

@Configuration(proxyBeanMethods = false)
public class H2ProjectionConversionConfiguration {

    @Bean
    ConversionService h2ProjectionConversionService() {
        DefaultConversionService conversionService = new DefaultConversionService();
        conversionService.addConverter(OffsetDateTime.class, Instant.class, OffsetDateTime::toInstant);
        return conversionService;
    }

    @Bean
    static BeanDefinitionRegistryPostProcessor replaceJpaRepositoryFactoryBeans() {
        return new BeanDefinitionRegistryPostProcessor() {
            @Override
            public void postProcessBeanDefinitionRegistry(BeanDefinitionRegistry registry) {
                for (String beanName : registry.getBeanDefinitionNames()) {
                    BeanDefinition beanDefinition = registry.getBeanDefinition(beanName);
                    if (JpaRepositoryFactoryBean.class.getName().equals(beanDefinition.getBeanClassName())) {
                        ((AbstractBeanDefinition) beanDefinition).setBeanClass(H2RepositoryFactoryBean.class);
                    }
                }
            }

            @Override
            public void postProcessBeanFactory(
                    org.springframework.beans.factory.config.ConfigurableListableBeanFactory beanFactory) {
            }
        };
    }

    public static class H2RepositoryFactoryBean<T extends Repository<S, I>, S, I>
            extends JpaRepositoryFactoryBean<T, S, I> {

        private ConversionService conversionService;

        public H2RepositoryFactoryBean(Class<? extends T> repositoryInterface) {
            super(repositoryInterface);
        }

        @Autowired
        void setConversionService(@Qualifier("h2ProjectionConversionService") ConversionService conversionService) {
            this.conversionService = conversionService;
        }

        @Override
        protected RepositoryFactorySupport createRepositoryFactory(EntityManager entityManager) {
            return new H2JpaRepositoryFactory(entityManager, conversionService);
        }
    }

    private static final class H2JpaRepositoryFactory extends JpaRepositoryFactory {

        private final ConversionService conversionService;

        private H2JpaRepositoryFactory(EntityManager entityManager, ConversionService conversionService) {
            super(entityManager);
            this.conversionService = conversionService;
        }

        @Override
        protected CollectionAwareProjectionFactory getProjectionFactory(
                ClassLoader classLoader,
                org.springframework.beans.factory.BeanFactory beanFactory) {
            CollectionAwareProjectionFactory factory = new H2ProjectionFactory(conversionService);
            if (classLoader != null) {
                factory.setBeanClassLoader(classLoader);
            }
            if (beanFactory != null) {
                factory.setBeanFactory(beanFactory);
            }
            return factory;
        }
    }

    private static final class H2ProjectionFactory extends CollectionAwareProjectionFactory {

        private final ConversionService conversionService;

        private H2ProjectionFactory(ConversionService conversionService) {
            this.conversionService = conversionService;
        }

        @Override
        protected MethodInterceptor postProcessAccessorInterceptor(
                MethodInterceptor interceptor,
                Object source,
                Class<?> projectionType) {
            return invocation -> {
                Object value = interceptor.invoke(invocation);
                if (value instanceof OffsetDateTime offsetDateTime
                        && invocation.getMethod().getReturnType() == Instant.class) {
                    return conversionService.convert(offsetDateTime, Instant.class);
                }
                return value;
            };
        }
    }
}
