/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.search;

import org.gridsuite.modification.server.RestClientConfig;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.nio.file.Path;

/**
 * Writes {@link ModificationSearchDataset#RESOURCE} again, after the dataset or the modification DTOs changed: run it
 * with {@code -Dtest=ModificationSearchDatasetGenerator -Djunit.jupiter.conditions.deactivate=org.junit.*DisabledCondition}.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Disabled("Run manually to write the dataset again")
class ModificationSearchDatasetGenerator {

    @Test
    void writeDataset() throws IOException {
        ModificationSearchDataset.write(new RestClientConfig().objectMapper(),
            Path.of("src/test/resources").resolve(ModificationSearchDataset.RESOURCE.substring(1)));
    }
}
