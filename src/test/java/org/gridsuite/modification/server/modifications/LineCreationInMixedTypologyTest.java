/**
 * Copyright (c) 2022, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.modifications;

import com.powsybl.iidm.network.Network;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.dto.LineCreationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.modifications.utils.factories.EquipmentCreationInfosFactory;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.junit.jupiter.api.Tag;

import java.util.UUID;

@Tag("IntegrationTest")
class LineCreationInMixedTypologyTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.createMixedTopology(networkUuid);
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentCreationInfosFactory.buildLineCreationInMixedTypology();
    }

    @Override
    protected ModificationInfos buildModificationUpdate() {
        return LineCreationInfos.builder()
            .stashed(false)
            .equipmentId("idLineEdited1")
            .equipmentName("nameLineEdited1")
            .r(200.0)
            .x(200.0)
            .g1(20.0)
            .b1(20.0)
            .g2(30.0)
            .b2(20.0)
            .voltageLevelId1("v1Edited")
            .busOrBusbarSectionId1("2.1")
            .voltageLevelId2("v3")
            .busOrBusbarSectionId2("bus3")
            .connectionName1("cn3Line1")
            .connectionDirection1(ConnectablePosition.Direction.BOTTOM)
            .connectionName2("cn4Line1")
            .connectionDirection2(ConnectablePosition.Direction.BOTTOM)
            .connectionPosition1(0)
            .connectionPosition2(0)
            .build();
    }

}
