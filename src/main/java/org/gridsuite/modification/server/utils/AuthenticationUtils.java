/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.utils;

import org.springframework.security.core.context.SecurityContextHolder;

/**
 * @author Florent MILLOT <florent.millot at rte-france.com>
 */
public final class AuthenticationUtils {

    private AuthenticationUtils() {
    }

    /**
     * @return the id of the user the request is made for, set by powsybl-ws-commons from the {@code userId} header
     */
    public static String getUserId() {
        return SecurityContextHolder.getContext().getAuthentication().getName();
    }
}
