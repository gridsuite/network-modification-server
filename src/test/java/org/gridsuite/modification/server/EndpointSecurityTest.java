/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import com.powsybl.ws.commons.security.restclient.AbstractEndpointSecurityTest;
import org.gridsuite.modification.server.utils.elasticsearch.DisableElasticsearch;
import org.springframework.boot.test.context.SpringBootTest;

import java.util.List;

/**
 * @author Florent MILLOT <florent.millot at rte-france.com>
 */
@SpringBootTest
@ContextConfigurationWithTestChannel
@DisableElasticsearch
class EndpointSecurityTest extends AbstractEndpointSecurityTest {

    @Override
    protected List<String> getControllerPackages() {
        return List.of("org.gridsuite.modification.server");
    }

    /**
     * Supervision endpoints are filtered by the gateway and are not directly accessible,
     * so we don't need to check permissions for them.
     */
    @Override
    protected List<Class<?>> getExcludedControllers() {
        return List.of(SupervisionController.class);
    }
}
