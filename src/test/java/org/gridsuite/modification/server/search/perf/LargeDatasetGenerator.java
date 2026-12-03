/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.search.perf;

import org.gridsuite.modification.server.RestClientConfig;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.nio.file.Path;

/**
 * PERFORMANCE TEST MATERIAL, NOT PRODUCTION CODE: writes {@link LargeDataset#RESOURCE} again.
 * Run with -Dtest=LargeDatasetGenerator -Djunit.jupiter.conditions.deactivate=org.junit.*DisabledCondition
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Disabled("Run manually to write the dataset again")
class LargeDatasetGenerator {

    @Test
    void writeDataset() throws IOException {
        LargeDataset.write(new RestClientConfig().objectMapper(),
            Path.of("src/test/resources").resolve(LargeDataset.RESOURCE.substring(1)));
    }
}
