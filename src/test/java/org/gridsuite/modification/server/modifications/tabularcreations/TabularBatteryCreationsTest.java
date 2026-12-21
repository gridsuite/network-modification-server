/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.modifications.tabularcreations;

import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.BatteryCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.dto.tabular.TabularPropertyInfos;
import org.gridsuite.modification.modifications.utils.factories.TabularModificationInfosFactory;
import org.gridsuite.modification.server.modifications.AbstractNetworkModificationTest;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.junit.jupiter.api.Tag;

import java.util.List;
import java.util.UUID;

/**
 * @author David Braquart <david.braquart_externe at rte-france.com>
 */
@Tag("IntegrationTest")
class TabularBatteryCreationsTest extends AbstractNetworkModificationTest {
    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        TabularCreationInfos modification = TabularModificationInfosFactory.buildTabularBatteryCreations();
        modification.getModifications().forEach(subModification -> subModification.setActivated(true));
        modification.getModifications().forEach(creation -> {
            BatteryCreationInfos batteryCreation = (BatteryCreationInfos) creation;
            batteryCreation.setReactiveCapabilityCurve(false);
            batteryCreation.setReactiveCapabilityCurvePoints(null);
            if (batteryCreation.getMinQ() == null) {
                batteryCreation.setMinQ(-1000.0);
            }
            if (batteryCreation.getMaxQ() == null) {
                batteryCreation.setMaxQ(1000.0);
            }
        });
        return modification;
    }

    @Override
    protected ModificationInfos buildModificationUpdate() {
        List<ModificationInfos> creations = List.of(
                BatteryCreationInfos.builder()
                        .stashed(false)
                        .equipmentId("B1").equipmentName("newName")
                        .minP(101.0).maxP(601.0).targetP(401.).targetQ(51.)
                        .build()
        );
        return TabularCreationInfos.builder()
                .modificationType(ModificationType.BATTERY_CREATION)
                .modifications(creations)
                .properties(List.of(TabularPropertyInfos.builder().name("P1").predefined(true).selected(true).build()))
                .stashed(false)
                .build();
    }

}
