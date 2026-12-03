/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.repositories;

import com.google.common.collect.Lists;
import com.powsybl.iidm.network.IdentifiableType;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.search.ModificationTarget;
import org.gridsuite.modification.search.SearchedModification;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.jdbc.core.namedparam.MapSqlParameterSource;
import org.springframework.jdbc.core.namedparam.NamedParameterJdbcTemplate;
import org.springframework.jdbc.core.namedparam.SqlParameterSource;
import org.springframework.stereotype.Repository;

import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.*;
import java.util.stream.Collectors;

/**
 * Index of what the modifications act on, filled when they are created.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Repository
public class ModificationSearchIndex {
    private static final Logger LOGGER = LoggerFactory.getLogger(ModificationSearchIndex.class);

    private static final int BATCH_SIZE = 1000;
    private static final String EQUIPMENT = "EQUIPMENT";
    private static final String FILTER = "FILTER";
    private static final String NOT_EVALUABLE = "NOT_EVALUABLE";

    private final NamedParameterJdbcTemplate jdbcTemplate;

    public ModificationSearchIndex(NamedParameterJdbcTemplate jdbcTemplate) {
        this.jdbcTemplate = jdbcTemplate;
    }

    public void index(List<UUID> modificationUuids, List<ModificationInfos> modifications) {
        List<SqlParameterSource> rows = new ArrayList<>();
        for (int i = 0; i < modifications.size(); i++) {
            UUID modificationUuid = modificationUuids.get(i);
            ModificationInfos modification = modifications.get(i);
            try {
                List<ModificationTarget> targets = modification.getTargetsStream().toList();
                for (int position = 0; position < targets.size(); position++) {
                    rows.add(toRow(modificationUuid, position, modification.getType(), targets.get(position)));
                }
            } catch (IllegalStateException | IllegalArgumentException e) {
                LOGGER.warn("Cannot index the modification {}: it will not be found by the searches", modificationUuid, e);
            }
        }
        Lists.partition(rows, BATCH_SIZE).forEach(batch -> jdbcTemplate.batchUpdate(
            "INSERT INTO modification_search_target (modification_id, position, modification_type, target_kind, equipment_type, equipment_id, filter_id, attributes) " +
                "VALUES (:modificationId, :position, :modificationType, :targetKind, :equipmentType, :equipmentId, :filterId, :attributes)",
            batch.toArray(SqlParameterSource[]::new)));
    }

    private static SqlParameterSource toRow(UUID modificationUuid, int position, ModificationType modificationType, ModificationTarget target) {
        MapSqlParameterSource row = new MapSqlParameterSource()
            .addValue("modificationId", modificationUuid)
            .addValue("position", position)
            .addValue("modificationType", modificationType == null ? null : modificationType.name())
            .addValue("equipmentType", null)
            .addValue("equipmentId", null)
            .addValue("filterId", null)
            .addValue("attributes", target.attributes().isEmpty() ? null : "," + String.join(",", target.attributes()) + ",");
        switch (target) {
            case ModificationTarget.Equipment equipment -> row.addValue("targetKind", EQUIPMENT)
                .addValue("equipmentType", name(equipment.type())).addValue("equipmentId", equipment.id());
            case ModificationTarget.Filter filter -> row.addValue("targetKind", FILTER)
                .addValue("equipmentType", name(filter.type())).addValue("filterId", filter.filterId());
            case ModificationTarget.NotEvaluable _ -> row.addValue("targetKind", NOT_EVALUABLE);
        }
        return row;
    }

    private static String name(IdentifiableType type) {
        return type == null ? null : type.name();
    }

    public Map<UUID, SearchedModification> findTargets(Collection<UUID> modificationUuids) {
        Map<UUID, ModificationType> types = new HashMap<>();
        Map<UUID, List<ModificationTarget>> targets = new HashMap<>();
        Lists.partition(List.copyOf(modificationUuids), BATCH_SIZE).forEach(batch -> jdbcTemplate.query(
            "SELECT modification_id, modification_type, target_kind, equipment_type, equipment_id, filter_id, attributes " +
                "FROM modification_search_target WHERE modification_id IN (:ids) ORDER BY modification_id, position",
            Map.of("ids", batch),
            (ResultSet resultSet) -> {
                UUID modificationUuid = resultSet.getObject("modification_id", UUID.class);
                String modificationType = resultSet.getString("modification_type");
                types.put(modificationUuid, modificationType == null ? null : ModificationType.valueOf(modificationType));
                targets.computeIfAbsent(modificationUuid, uuid -> new ArrayList<>()).add(toTarget(resultSet));
            }));
        return targets.entrySet().stream().collect(Collectors.toMap(Map.Entry::getKey,
            entry -> new SearchedModification(entry.getKey(), types.get(entry.getKey()), entry.getValue())));
    }

    private static ModificationTarget toTarget(ResultSet resultSet) throws SQLException {
        String equipmentType = resultSet.getString("equipment_type");
        IdentifiableType type = equipmentType == null ? null : IdentifiableType.valueOf(equipmentType);
        String attributes = resultSet.getString("attributes");
        Set<String> attributeSet = attributes == null ? Set.of()
            : Arrays.stream(attributes.split(",")).filter(attribute -> !attribute.isEmpty()).collect(Collectors.toCollection(LinkedHashSet::new));
        return switch (resultSet.getString("target_kind")) {
            case EQUIPMENT -> new ModificationTarget.Equipment(resultSet.getString("equipment_id"), type, attributeSet);
            case FILTER -> new ModificationTarget.Filter(resultSet.getObject("filter_id", UUID.class), type, attributeSet);
            default -> ModificationTarget.NOT_EVALUABLE;
        };
    }
}
