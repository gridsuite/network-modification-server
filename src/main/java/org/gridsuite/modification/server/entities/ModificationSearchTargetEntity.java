/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.entities;

import com.powsybl.iidm.network.IdentifiableType;
import jakarta.persistence.*;
import lombok.Getter;
import lombok.NoArgsConstructor;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.search.ModificationTarget;
import org.gridsuite.modification.server.utils.JsonSetConverter;

import java.util.Set;
import java.util.UUID;

/**
 * A target of a modification, indexed at its creation to search modifications.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@NoArgsConstructor
@Getter
@Entity
@Table(name = "modification_search_target",
    indexes = @Index(name = "modification_search_target_modification_id_idx", columnList = "modification_id"))
public class ModificationSearchTargetEntity {

    public enum TargetKind { EQUIPMENT, FILTER, NOT_EVALUABLE }

    @Id
    @GeneratedValue(strategy = GenerationType.AUTO)
    @Column(name = "id")
    private UUID id;

    @ManyToOne(fetch = FetchType.LAZY)
    @JoinColumn(name = "modification_id", foreignKey = @ForeignKey(name = "modification_search_target_modification_id_fk"))
    private ModificationEntity modification;

    @Column(name = "modification_type")
    @Enumerated(EnumType.STRING)
    private ModificationType modificationType;

    @Column(name = "target_kind")
    @Enumerated(EnumType.STRING)
    private TargetKind targetKind;

    @Column(name = "equipment_type")
    @Enumerated(EnumType.STRING)
    private IdentifiableType equipmentType;

    @Column(name = "equipment_id")
    private String equipmentId;

    @Column(name = "filter_id")
    private UUID filterId;

    @Column(name = "attributes", columnDefinition = "CLOB")
    @Convert(converter = JsonSetConverter.class)
    private Set<String> attributes;

    public ModificationSearchTargetEntity(ModificationEntity modification, ModificationType modificationType, ModificationTarget target) {
        this.modification = modification;
        this.modificationType = modificationType;
        this.attributes = target.attributes();
        switch (target) {
            case ModificationTarget.Equipment equipment -> {
                targetKind = TargetKind.EQUIPMENT;
                equipmentType = equipment.type();
                equipmentId = equipment.id();
            }
            case ModificationTarget.Filter filter -> {
                targetKind = TargetKind.FILTER;
                equipmentType = filter.type();
                filterId = filter.filterId();
            }
            case ModificationTarget.NotEvaluable _ -> targetKind = TargetKind.NOT_EVALUABLE;
        }
    }

    public record Row(UUID modificationId, ModificationType modificationType, TargetKind targetKind, IdentifiableType equipmentType,
                      String equipmentId, UUID filterId, Set<String> attributes) {
        public ModificationTarget toTarget() {
            return switch (targetKind) {
                case EQUIPMENT -> new ModificationTarget.Equipment(equipmentId, equipmentType, attributes);
                case FILTER -> new ModificationTarget.Filter(filterId, equipmentType, attributes);
                case NOT_EVALUABLE -> ModificationTarget.NOT_EVALUABLE;
            };
        }
    }
}
