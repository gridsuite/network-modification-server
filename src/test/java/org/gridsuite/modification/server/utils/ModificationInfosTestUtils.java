/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.utils;

import org.gridsuite.modification.dto.CompositeModificationInfos;
import org.gridsuite.modification.dto.LoadModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.ModificationReferenceInfos;

import java.util.List;
import java.util.UUID;

/**
 * Minimal modifications for the tests not caring about their content.
 *
 * @author Florent MILLOT <florent.millot at rte-france.com>
 */
public final class ModificationInfosTestUtils {

    private ModificationInfosTestUtils() {
    }

    public static ModificationReferenceInfos reference(UUID referencedId, ModificationReferenceInfos.Type type) {
        return reference(referencedId, type, null);
    }

    public static ModificationReferenceInfos reference(UUID referencedId, ModificationReferenceInfos.Type type, ModificationInfos referencedInfos) {
        return ModificationReferenceInfos.builder()
                .uuid(UUID.randomUUID())
                .referenceType(type)
                .referencedId(referencedId)
                .referencedInfos(referencedInfos)
                .stashed(false)
                .build();
    }

    public static CompositeModificationInfos composite(ModificationInfos... children) {
        return composite(List.of(children));
    }

    public static CompositeModificationInfos composite(List<ModificationInfos> children) {
        return CompositeModificationInfos.builder()
                .uuid(UUID.randomUUID())
                .modificationsInfos(children)
                .build();
    }

    public static LoadModificationInfos dummyModification() {
        return dummyModification("dummyEquipmentId");
    }

    public static LoadModificationInfos dummyModification(UUID uuid) {
        return LoadModificationInfos.builder()
                .uuid(uuid)
                .equipmentId("dummyEquipmentId")
                .build();
    }

    public static LoadModificationInfos dummyModification(String equipmentId) {
        return LoadModificationInfos.builder()
                .uuid(UUID.randomUUID())
                .equipmentId(equipmentId)
                .build();
    }
}
