/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.entities;

import jakarta.persistence.*;
import lombok.EqualsAndHashCode;
import lombok.Getter;
import lombok.NoArgsConstructor;

import java.io.Serializable;
import java.util.UUID;

/**
 * A target of a modification in the search index, read and written by {@code ModificationSearchIndex}.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@NoArgsConstructor
@Getter
@Entity
@IdClass(ModificationSearchTargetEntity.ModificationSearchTargetId.class)
@Table(name = "modification_search_target")
public class ModificationSearchTargetEntity {

    // no index on modification_id: the (modification_id, position) primary key already covers it
    @Id
    @ManyToOne(fetch = FetchType.LAZY)
    @JoinColumn(name = "modification_id", foreignKey = @ForeignKey(name = "modification_search_target_modification_id_fk"))
    private ModificationEntity modification;

    @Id
    @Column(name = "position")
    private Integer position;

    @Column(name = "modification_type")
    private String modificationType;

    @Column(name = "target_kind", length = 32, nullable = false)
    private String targetKind;

    @Column(name = "equipment_type", length = 64)
    private String equipmentType;

    @Column(name = "equipment_id")
    private String equipmentId;

    @Column(name = "filter_id")
    private UUID filterId;

    @Column(name = "attributes", columnDefinition = "CLOB")
    private String attributes;

    @NoArgsConstructor
    @EqualsAndHashCode
    public static class ModificationSearchTargetId implements Serializable {
        private UUID modification;
        private Integer position;
    }
}
