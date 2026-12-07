/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.repositories;

import org.gridsuite.modification.server.entities.ModificationSearchTargetEntity;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;
import org.springframework.stereotype.Repository;

import java.util.Collection;
import java.util.List;
import java.util.UUID;

/**
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Repository
public interface ModificationSearchTargetRepository extends JpaRepository<ModificationSearchTargetEntity, UUID> {
    @Query("SELECT new org.gridsuite.modification.server.entities.ModificationSearchTargetEntity$Row(t.modification.id, t.modificationType, " +
        "t.targetKind, t.equipmentType, t.equipmentId, t.filterId, t.attributes) FROM ModificationSearchTargetEntity t WHERE t.modification.id IN :modificationIds")
    List<ModificationSearchTargetEntity.Row> findAllByModificationIdIn(Collection<UUID> modificationIds);
}
