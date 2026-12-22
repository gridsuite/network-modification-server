/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.modifications.byfilter.assignment;

import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.filter.utils.EquipmentType;
import org.gridsuite.modification.dto.byfilter.assignment.AssignmentInfos;
import org.gridsuite.modification.dto.byfilter.assignment.DoubleAssignmentInfos;
import org.gridsuite.modification.dto.byfilter.equipmentfield.LineField;
import org.gridsuite.modification.modifications.utils.factories.ByAssignmentModificationInfosFactory;

import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import static org.gridsuite.modification.modifications.utils.factories.FactoriesConstants.*;
import static org.gridsuite.modification.server.utils.NetworkUtil.createLine;

/**
 * @author Etienne Lesot <etienne.lesot at rte-france.com>
 */
public class LineModificationByAssignmentTest extends AbstractModificationByAssignmentTest {
    private static final String LINE_ID_1 = "line_1";
    private static final String LINE_ID_2 = "line_2";
    private static final String LINE_ID_3 = "line_3";
    private static final String LINE_ID_4 = "line_4";
    private static final String LINE_ID_5 = "line_5";
    private static final String LINE_ID_6 = "line_6";

    @Override
    protected void createEquipments() {
        createLine(getNetwork(), LINE_ID_1, LINE_ID_1, "v1", "v2", 21, 21, 2,
            1, 3, 4, 0.001, 0.0015,
            "line_1", 11, ConnectablePosition.Direction.TOP,
            "line_1", 22, ConnectablePosition.Direction.BOTTOM);

        createLine(getNetwork(), LINE_ID_2, LINE_ID_2, "v1", "v2", 33, 44, 3,
            3, 5, 1, 0.002, 0.0025,
            "line_2", 33, ConnectablePosition.Direction.TOP,
            "line_2", 44, ConnectablePosition.Direction.BOTTOM);

        createLine(getNetwork(), LINE_ID_3, LINE_ID_3, "v2", "v4", 33, 44, 3,
            3, 5, 1, 0.002, 0.0025,
            "line_3", 10, ConnectablePosition.Direction.TOP,
            "line_3", 20, ConnectablePosition.Direction.BOTTOM);

        createLine(getNetwork(), LINE_ID_4, LINE_ID_4, "v2", "v4", 35, 45, 3,
            3, 5, 1, 0.002, 0.0025,
            "line_4", 11, ConnectablePosition.Direction.TOP,
            "line_4", 21, ConnectablePosition.Direction.BOTTOM);

        createLine(getNetwork(), LINE_ID_5, LINE_ID_5, "v2", "v4", 45, 55, 3,
            3, 5, 1, 0.002, 0.0025,
            "line_5", 12, ConnectablePosition.Direction.TOP,
            "line_5", 22, ConnectablePosition.Direction.BOTTOM);

        createLine(getNetwork(), LINE_ID_6, LINE_ID_6, "v2", "v4", 55, 65, 3,
            3, 5, 1, 0.002, 0.0025,
            "line_6", 13, ConnectablePosition.Direction.TOP,
            "line_6", 23, ConnectablePosition.Direction.BOTTOM);
    }

    private static final Map<UUID, Set<String>> FILTER_MAPPING = Map.of(
            FILTER_ID_1, Set.of(LINE_ID_1, LINE_ID_2),
            FILTER_ID_2, Set.of(LINE_ID_1, LINE_ID_3),
            FILTER_ID_3, Set.of(LINE_ID_4, LINE_ID_5),
            FILTER_ID_4, Set.of(LINE_ID_4, LINE_ID_6)
    );

    @Override
    protected Map<UUID, Set<String>> getFilterMapping() {
        return FILTER_MAPPING;
    }

    @Override
    protected List<AssignmentInfos<?>> getAssignmentInfos() {
        return ByAssignmentModificationInfosFactory.buildLineModificationByAssignmentInfos();
    }

    @Override
    protected List<AssignmentInfos<?>> getUpdatedAssignmentInfos() {
        DoubleAssignmentInfos assignmentInfos1 = DoubleAssignmentInfos.builder()
            .editedField(LineField.B1.name())
            .value(0.1)
            .filters(List.of(FILTER1))
            .build();

        return List.of(assignmentInfos1);
    }

    @Override
    protected IdentifiableType getIdentifiableType() {
        return IdentifiableType.LINE;
    }

    @Override
    protected EquipmentType getEquipmentType() {
        return EquipmentType.LINE;
    }
}
