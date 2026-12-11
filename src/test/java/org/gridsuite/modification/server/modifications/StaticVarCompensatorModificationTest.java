/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.modifications;

import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.modifications.utils.factories.EquipmentModificatonInfosFactory;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import java.util.UUID;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
@Tag("IntegrationTest")
class StaticVarCompensatorModificationTest extends AbstractInjectionModificationTest {
    private static final String SVC_ID = "v3Compensator";

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.create(networkUuid, true);
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentModificatonInfosFactory.buildStaticVarCompensatorModification();
    }

    @Override
    protected ModificationInfos buildModificationUpdate() {
        return StaticVarCompensatorModificationInfos.builder()
                .stashed(false)
                .equipmentId("idCompensatorEdited")
                .equipmentName(new AttributeModification<>("nameEdited", OperationType.SET))
                .minQAtNominalV(new AttributeModification<>(10., OperationType.SET))
                .maxQAtNominalV(new AttributeModification<>(20., OperationType.SET))
                .regulating(new AttributeModification<>(false, OperationType.SET))
                .voltageRegulationType(new AttributeModification<>(VoltageRegulationType.LOCAL, OperationType.SET))
                .standbyAutomatonOn(new AttributeModification<>(false, OperationType.SET))
                .build();
    }

    @Test
    void testDisconnection() throws Exception {
        assertChangeConnectionState(getNetwork().getStaticVarCompensator(SVC_ID), false);
    }

    @Test
    void testConnection() throws Exception {
        assertChangeConnectionState(getNetwork().getStaticVarCompensator(SVC_ID), true);
    }
}
