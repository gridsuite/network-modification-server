/**
 * Copyright (c) 2024, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.modifications;

import com.powsybl.iidm.network.Network;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.StaticVarCompensatorCreationInfos;
import org.gridsuite.modification.dto.VoltageRegulationType;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.utils.factories.EquipmentCreationInfosFactory;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.springframework.http.MediaType;

import java.util.UUID;

import static org.gridsuite.modification.error.NetworkModificationExceptionType.BUS_NOT_FOUND;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.EQUIPMENT_NOT_FOUND;
import static org.gridsuite.modification.server.report.NetworkModificationServerReportResourceBundle.ERROR_MESSAGE_KEY;
import static org.gridsuite.modification.server.utils.TestUtils.assertLogMessage;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * @author Ghazwa Rehili <ghazwa.rehili at rte-france.com>
 */
@Tag("IntegrationTest")
class StaticVarCompensatorCreationInBusBreakerTest extends AbstractNetworkModificationTest {

    @Override
    protected Network createNetwork(UUID networkUuid) {
        return NetworkCreation.createBusBreaker(networkUuid);
    }

    @Override
    protected ModificationInfos buildModification() {
        return EquipmentCreationInfosFactory.buildStaticVarCompensatorCreationInBusBreaker();
    }

    @Override
    protected ModificationInfos buildModificationUpdate() {
        return StaticVarCompensatorCreationInfos.builder()
                .stashed(false)
                .equipmentId("idStaticVarCompensator2Edited")
                .equipmentName("staticVarCompensatorNameEdited")
                .voltageRegulationType(VoltageRegulationType.LOCAL)
                .regulatingTerminalId("idStaticVarCompensator1")
                .regulatingTerminalType("STATIC_VAR_COMPENSATOR")
                .regulatingTerminalVlId("v1")
                .build();
    }

    @Test
    void testCreateWithBusBarSectionErrors() throws Exception {
        StaticVarCompensatorCreationInfos staticVarCompensatorCreationInfos = (StaticVarCompensatorCreationInfos) buildModification();
        staticVarCompensatorCreationInfos.setBusOrBusbarSectionId("notFoundBus");
        String body = getJsonBody(staticVarCompensatorCreationInfos, null);

        mockMvc.perform(post(getNetworkModificationUri()).content(body).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        assertLogMessage(new NetworkModificationException(BUS_NOT_FOUND, "notFoundBus").getMessage(),
                ERROR_MESSAGE_KEY, reportService);
    }

    @Test
    void testCreateWithRegulatedTerminalError() throws Exception {
        StaticVarCompensatorCreationInfos staticVarCompensatorCreationInfos = (StaticVarCompensatorCreationInfos) buildModification();
        staticVarCompensatorCreationInfos.setVoltageRegulationType(VoltageRegulationType.DISTANT);
        staticVarCompensatorCreationInfos.setRegulatingTerminalVlId("v1");
        staticVarCompensatorCreationInfos.setRegulatingTerminalId("test");
        staticVarCompensatorCreationInfos.setRegulatingTerminalType("STATIC_VAR_COMPENSATOR");

        String staticVarCompensatorInfosJson = getJsonBody(staticVarCompensatorCreationInfos, null);
        mockMvc.perform(post(getNetworkModificationUri()).content(staticVarCompensatorInfosJson).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        assertLogMessage(new NetworkModificationException(EQUIPMENT_NOT_FOUND, "Equipment with id=test not found with type STATIC_VAR_COMPENSATOR").getMessage(),
                ERROR_MESSAGE_KEY, reportService);
    }

}
