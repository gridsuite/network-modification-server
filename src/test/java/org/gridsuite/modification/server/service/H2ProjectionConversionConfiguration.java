/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with
  this file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import org.springframework.beans.factory.config.BeanFactoryPostProcessor;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.convert.support.GenericConversionService;

import java.lang.reflect.Field;
import java.time.Instant;
import java.time.OffsetDateTime;

@Configuration(proxyBeanMethods = false)
public final class H2ProjectionConversionConfiguration {

    private H2ProjectionConversionConfiguration() {
    }

    @Bean
    static BeanFactoryPostProcessor registerH2ProjectionConverter() {
        return beanFactory -> {
            try {
                Class<?> projectionFactory = Class.forName("org.springframework.data.projection.ProxyProjectionFactory");
                Field field = projectionFactory.getDeclaredField("CONVERSION_SERVICE");
                if (!field.trySetAccessible()) {
                    throw new IllegalStateException("Cannot access Spring Data's projection conversion service");
                }
                GenericConversionService conversionService = (GenericConversionService) field.get(null);
                conversionService.addConverter(OffsetDateTime.class, Instant.class, OffsetDateTime::toInstant);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException("Cannot register the H2 projection converter", e);
            }
        };
    }
}
