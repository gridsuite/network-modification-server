/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.repositories;

import org.gridsuite.modification.server.dto.ModificationApplicability;
import org.gridsuite.modification.server.dto.ModificationReferenceData;
import org.gridsuite.modification.server.entities.CompositeModificationEntity;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.entities.ModificationReferenceEntity;
import org.springframework.data.jpa.repository.*;
import org.springframework.data.repository.query.Param;
import org.springframework.stereotype.Repository;

import java.time.Instant;
import java.util.*;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 */
@Repository
public interface ModificationRepository extends JpaRepository<ModificationEntity, UUID> {

    @Query(value = "SELECT m FROM ModificationEntity m WHERE m.container.id = ?1 AND m.stashed = ?2 order by m.modificationsOrder")
    List<ModificationEntity> findAllByContainerId(@Param("containerId") UUID containerId, @Param("stashed") Boolean stashed);

    /**
     * @return the modifications of the container that are applied on the given root network tag, that is the activated
     * ones the tag does not deactivate. A reference is resolved to the shared modification carrying the applicability.
     * A modification without applicability for the tag is kept, for the applicator to reject it and throw an exception.
     */
    @Query("""
            SELECT m FROM ModificationEntity m
            LEFT JOIN ModificationRootNetworkApplicabilityEntity a
                   ON a.modification.id = COALESCE(TREAT(m AS ModificationReferenceEntity).referencedId, m.id)
                  AND a.rootNetworkTag = :rootNetworkTag
            WHERE m.container.id = :containerId AND m.stashed = false AND m.activated = true
              AND COALESCE(a.applicable, true)
            ORDER BY m.modificationsOrder
            """)
    List<ModificationEntity> findAllActiveModificationsByContainerId(@Param("containerId") UUID containerId,
                                                                    @Param("rootNetworkTag") String rootNetworkTag);

    @Query(value = "SELECT new ModificationEntity(m.id, m.name, m.type, m.date, m.stashed, m.activated, m.messageType, m.messageValues, m.description) "
            + "FROM ModificationEntity m WHERE m.id IN (?1) order by m.modificationsOrder")
    List<ModificationEntity> findMetadataByIdIn(List<UUID> uuids);

    @Query(value = "SELECT new ModificationEntity(m.id, m.name, m.description, m.type) FROM ModificationEntity m WHERE m.id IN (?1)")
    List<ModificationEntity> findBaseByIdIn(List<UUID> uuids);

    @Query(value = "SELECT m FROM ModificationEntity m WHERE m.id IN (?1) ORDER BY m.modificationsOrder")
    List<ModificationEntity> findAllByIdIn(List<UUID> uuids);

    /**
     * @return the given modifications, their applicabilities loaded with them
     */
    @EntityGraph(attributePaths = "applicabilities", type = EntityGraph.EntityGraphType.LOAD)
    List<ModificationEntity> findAllWithApplicabilitiesByIdIn(Collection<UUID> uuids);

    /**
     * @return one row per applicability entry: the modification id, the root network tag and whether it is applicable.
     * A reference has no applicability of its own, so it is resolved to the shared modification it points to.
     */
    @Query("""
            SELECT new org.gridsuite.modification.server.dto.ModificationApplicability(m.id, a.rootNetworkTag, a.applicable)
            FROM ModificationEntity m
            JOIN ModificationRootNetworkApplicabilityEntity a
                 ON a.modification.id = COALESCE(TREAT(m AS ModificationReferenceEntity).referencedId, m.id)
            WHERE m.id IN (:uuids)
            """)
    List<ModificationApplicability> findApplicabilitiesByIdIn(@Param("uuids") Collection<UUID> uuids);

    /**
     * @return the IDs of every modification held by the given containers, the content of their composites included. The
     * references are returned, but not the shared modifications they point to, nor their content.
     */
    @Query("""
        WITH descendants AS (
            SELECT m.id AS id FROM ModificationEntity m WHERE m.container.id IN (:containerIds)
            UNION
            SELECT m.id AS id FROM ModificationEntity m JOIN descendants d ON m.container.id = d.id
        )
        SELECT d.id FROM descendants d
        """)
    List<UUID> findAllDescendantModificationIdsByContainerIds(@Param("containerIds") Collection<UUID> containerIds);

    /**
     * @return the shared modifications the references among {@code ids} point to, deduplicated: several references
     * may well point to the same one.
     */
    @Query("SELECT DISTINCT r.referencedId FROM ModificationReferenceEntity r WHERE r.id IN :ids")
    List<UUID> findReferencedModificationIds(@Param("ids") Collection<UUID> ids);

    @Query(value = "SELECT r from ModificationReferenceEntity r WHERE r.id IN (?1)")
    List<ModificationReferenceEntity> findReferenceModificationByIdIn(List<UUID> uuids);

    /**
     * @return true if at least one modification reference points to {@code referencedId}
     */
    @Query("SELECT COUNT(r) > 0 FROM ModificationReferenceEntity r WHERE r.referencedId = :referencedId")
    boolean isModificationReferenced(@Param("referencedId") UUID referencedId);

    /**
     * @return those of {@code referencedIds} at least one modification reference points to
     */
    @Query("SELECT DISTINCT r.referencedId FROM ModificationReferenceEntity r WHERE r.referencedId IN :referencedIds")
    List<UUID> findReferencedIdsIn(@Param("referencedIds") Collection<UUID> referencedIds);

    /**
     * Copies the applicability of {@code fromTag} to {@code toTag}.
     */
    @Modifying
    @Query("""
        INSERT INTO ModificationRootNetworkApplicabilityEntity (modification, rootNetworkTag, applicable)
        SELECT a.modification, :toTag, a.applicable
          FROM ModificationRootNetworkApplicabilityEntity a
         WHERE a.modification.id IN (:ids) AND a.rootNetworkTag = :fromTag
        """)
    void copyRootNetworkApplicability(@Param("ids") Collection<UUID> ids, @Param("fromTag") String fromTag, @Param("toTag") String toTag);

    @Modifying
    @Query("""
        UPDATE ModificationRootNetworkApplicabilityEntity a SET a.rootNetworkTag = :toTag
         WHERE a.modification.id IN (:ids) AND a.rootNetworkTag = :fromTag
        """)
    void renameRootNetworkApplicability(@Param("ids") Collection<UUID> ids, @Param("fromTag") String fromTag, @Param("toTag") String toTag);

    @Modifying
    @Query("DELETE FROM ModificationRootNetworkApplicabilityEntity a WHERE a.modification.id IN (:ids) AND a.rootNetworkTag IN (:tags)")
    void deleteRootNetworkApplicabilities(@Param("ids") Collection<UUID> ids, @Param("tags") Collection<String> tags);

    @Query(value = "SELECT m FROM ModificationEntity m WHERE m.id IN (?1) ORDER BY m.modificationsOrder desc")
    List<ModificationEntity> findAllByIdInReverse(List<UUID> uuids);

    @Query(value = "SELECT cast(modifications_id AS VARCHAR) FROM tabular_modifications_modifications WHERE tabular_modifications_entity_id = :uuid", nativeQuery = true)
    List<UUID> findSubModificationIdsByTabularModificationId(UUID uuid);

    @Query(value = "SELECT cast(modifications_id AS VARCHAR) FROM tabular_modifications_modifications WHERE tabular_modifications_entity_id = :uuid ORDER BY modifications_order", nativeQuery = true)
    List<UUID> findSubModificationIdsByTabularModificationIdOrderByModificationsOrder(UUID uuid);

    // children of one / many containers (no type param — id disambiguates)
    @Query("SELECT m FROM ModificationEntity m WHERE m.container.id = :containerId ORDER BY m.modificationsOrder ASC")
    List<ModificationEntity> findAllByContainer(@Param("containerId") UUID containerId);

    @Query(value = """
            SELECT CAST(m.container_id AS VARCHAR)
              FROM modification m
              JOIN modification_container c ON c.type = 'COMPOSITE' AND c.id = m.container_id
             WHERE m.id = :uuid
            """, nativeQuery = true)
    UUID findCompositeContainerIdByModificationId(@Param("uuid") UUID uuid);

    /**
     * @return the references among the given modifications, the others being ignored
     */
    @Query("""
            SELECT new org.gridsuite.modification.server.dto.ModificationReferenceData(r.id, r.referencedId,
                       CASE WHEN TYPE(c) = CompositeContainerEntity THEN c.id ELSE NULL END)
              FROM ModificationReferenceEntity r
              LEFT JOIN r.container c
             WHERE r.id IN :uuids
            """)
    List<ModificationReferenceData> findModificationReferenceDataByIdIn(@Param("uuids") Collection<UUID> uuids);

    interface CompositeContainer {
        String getId();

        String getContainerId();
    }

    /**
     * @return one row per modification actually nested in a composite; modifications sitting directly under a
     * group have no row
     */
    @Query(value = """
            SELECT CAST(m.id AS VARCHAR) AS id, CAST(m.container_id AS VARCHAR) AS container_id
              FROM modification m
              JOIN modification_container c ON c.type = 'COMPOSITE' AND c.id = m.container_id
             WHERE m.id IN :uuids
            """, nativeQuery = true)
    List<CompositeContainer> findCompositeContainersByModificationIdIn(@Param("uuids") Collection<UUID> uuids);

    @Query("""
          SELECT COUNT(m) FROM ModificationEntity m
          WHERE m.container.id = :containerId AND m.stashed = :stashed
        """)
    int countByContainerAndStashed(@Param("containerId") UUID containerId, @Param("stashed") boolean stashed);

    @Query(value = "SELECT cast(operational_limits_groups_id AS VARCHAR) FROM line_modification_operational_limits_groups WHERE branch_id IN ?1", nativeQuery = true)
    List<UUID> findLineModificationOpLimitsGroupsIdsByBranchIds(List<UUID> uuids);

    @Query(value = "SELECT cast(operational_limits_groups_id AS VARCHAR) FROM two_windings_transformer_modification_operational_limits_groups WHERE branch_id IN ?1", nativeQuery = true)
    List<UUID> findTwtModificationOpLimitsGroupsIdsByBranchIds(List<UUID> uuids);

    @Query(value = "SELECT cast(current_limits_id AS VARCHAR) FROM operational_limits_group_modification WHERE uuid IN ?1", nativeQuery = true)
    List<UUID> findCurrentLimitsIdsByOpLimitsGroupsIds(List<UUID> uuids);

    void deleteAllByIdIn(List<UUID> ids);

    // still just a PK existence probe, but on the leaf table
    @Query("SELECT c.id FROM CompositeModificationEntity c WHERE c.id IN :ids")
    Set<UUID> findExistingCompositeModificationIds(@Param("ids") List<UUID> ids);

    /**
     * Recursively returns all <em>composite</em> descendants of the {@code compositeUuids}
     * (i.e. only the composites in their subtrees, leaves excluded).
     */
    @NativeQuery("""
        WITH RECURSIVE descendants(id) AS (
            SELECT m.id
              FROM modification m
             WHERE m.container_id IN (:compositeUuids)
            UNION ALL
            SELECT m.id
              FROM modification m
              JOIN descendants d ON m.container_id = d.id
        )
        SELECT CAST(c.id AS VARCHAR)
          FROM composite_modification c
         WHERE c.id IN (SELECT id FROM descendants)
        """)
    List<UUID> findOnlyCompositeChildrenUuids(@Param("compositeUuids") Collection<UUID> compositeUuids);

    /**
     * @return distinct ancestor composite modifications uuids of {@code modificationUuids} which are referenced,
     * closest first; empty if none of the modifications is nested in a shared composite
     */
    @NativeQuery("""
        WITH RECURSIVE ancestors(id, level) AS (
            SELECT m.container_id, 1
              FROM modification m
             WHERE m.id IN (:modificationUuids)
            UNION ALL
            SELECT comp.container_id, a.level + 1
              FROM ancestors a
              JOIN modification_container c ON c.id = a.id AND c.type = 'COMPOSITE'
              JOIN modification comp ON comp.id = a.id
        )
        SELECT CAST(a.id AS VARCHAR)
          FROM ancestors a
         WHERE EXISTS (SELECT 1 FROM modification_reference r WHERE r.referenced_id = a.id)
         GROUP BY a.id
         ORDER BY MIN(a.level)
        """)
    List<UUID> findAllReferencedModificationAncestorsUuids(@Param("modificationUuids") Collection<UUID> modificationUuids);

    /**
     * @return the modifications held by no container among {@code modificationUuids} and the composites they are nested
     * in: they belong to no group, so they are elements of the directory, referenced or not
     */
    @NativeQuery("""
        WITH RECURSIVE ancestors(id, container_id) AS (
            SELECT m.id, m.container_id
              FROM modification m
             WHERE m.id IN (:modificationUuids)
            UNION ALL
            SELECT comp.id, comp.container_id
              FROM ancestors a
              JOIN modification comp ON comp.id = a.container_id
        )
        SELECT DISTINCT CAST(a.id AS VARCHAR)
          FROM ancestors a
         WHERE a.container_id IS NULL
        """)
    List<UUID> findRootModificationIdsWithoutContainer(@Param("modificationUuids") Collection<UUID> modificationUuids);

    /**
     * @return uuid of the group holding {@code modificationUuid}, directly or through any number of composites;
     * null if the modification doesn't belong to a group (e.g. it is inside a shared composite)
     */
    @NativeQuery("""
        WITH RECURSIVE ancestors(id) AS (
            SELECT m.container_id
              FROM modification m
             WHERE m.id = :modificationUuid
            UNION ALL
            SELECT comp.container_id
              FROM ancestors a
              JOIN modification_container c ON c.id = a.id AND c.type = 'COMPOSITE'
              JOIN modification comp ON comp.id = a.id
        )
        SELECT CAST(a.id AS VARCHAR)
          FROM ancestors a
          JOIN modification_container c ON c.id = a.id AND c.type = 'GROUP'
        """)
    UUID findGroupIdByModificationId(@Param("modificationUuid") UUID modificationUuid);

    /**
     * Returns the composite UUID followed by every descendant UUID (composites <em>and</em> leaves),
     * ordered depth-first by {@code modifications_order} at each level.
     */
    @NativeQuery("""
        WITH RECURSIVE hierarchy(id, path) AS (
            SELECT CAST(:compositeUuid AS uuid), ARRAY[0]
            UNION ALL
            SELECT m.id, h.path || m.modifications_order
              FROM modification m
              JOIN hierarchy h ON m.container_id = h.id
        )
        SELECT CAST(id AS VARCHAR) FROM hierarchy ORDER BY path
        """)
    List<UUID> findAllChildrenUuids(@Param("compositeUuid") UUID compositeUuid);

    /**
     * The metadata of a modification, with its container: a group or a composite, or the reference pointing at it.
     */
    interface ChildModificationMetadata {
        UUID getContainerId();

        UUID getId();

        String getName();

        String getType();

        Instant getDate();

        Boolean getStashed();

        Boolean getActivated();

        String getMessageType();

        String getMessageValues();

        String getDescription();

        default ModificationEntity toModificationEntity() {
            return new ModificationEntity(getId(), getName(), getType(), getDate(), getStashed(), getActivated(), getMessageType(), getMessageValues(), getDescription());
        }
    }

    /**
     * @param containerId the group or the composite whose tree is read, the root of the result
     * @param stashed the stashed state of the root modifications of the container to keep, all of them when null
     * @return the ordered metadata of every child of the given container at any depth, each with its container: the children of
     * a composite are its unstashed content, and a reference contains the shared modification it points to.
     */
    @Query("""
        WITH tree AS (
            SELECT m.container.id AS container_id, m.id AS id, m.name AS name, m.type AS type, m.date AS date,
                   m.stashed AS stashed, m.activated AS activated, m.messageType AS message_type,
                   m.messageValues AS message_values, CAST(m.description AS String) AS description,
                   m.modificationsOrder AS modifications_order
              FROM ModificationEntity m
             WHERE m.container.id = :containerId
               AND (:stashed IS NULL OR m.stashed = :stashed)
            UNION
            SELECT t.id, m.id, m.name, m.type, m.date, m.stashed, m.activated, m.messageType, m.messageValues,
                   CAST(m.description AS String), m.modificationsOrder
              FROM tree t
              LEFT JOIN ModificationReferenceEntity r ON r.id = t.id
              JOIN ModificationEntity m ON (m.container.id = t.id AND m.stashed = false) OR m.id = r.referencedId
        )
        SELECT CAST(t.container_id AS String) AS containerId, CAST(t.id AS String) AS id, t.name AS name, t.type AS type, t.date AS date,
               t.stashed AS stashed, t.activated AS activated, t.message_type AS messageType,
               t.message_values AS messageValues, t.description AS description
          FROM tree t
         ORDER BY t.container_id, t.modifications_order
        """)
    List<ChildModificationMetadata> findAllChildrenMetadata(@Param("containerId") UUID containerId, @Param("stashed") Boolean stashed);

    @EntityGraph(attributePaths = {"content.modifications"}, type = EntityGraph.EntityGraphType.LOAD)
    List<CompositeModificationEntity> findAllCompositesWithModificationsByIdIn(List<UUID> compositeUuids);

    /**
     * @return whether at least one of {@code containerIds} (groups or composites) holds a modification reference,
     * directly or nested in any of its composite descendants
     */
    @NativeQuery("""
            WITH RECURSIVE descendants(id, type) AS (
                SELECT m.id, m.type
                  FROM modification m
                 WHERE m.container_id IN (:containerIds)
                UNION ALL
                SELECT m.id, m.type
                  FROM modification m
                  JOIN descendants d ON m.container_id = d.id
            )
            SELECT EXISTS (SELECT 1 FROM descendants WHERE type = 'MODIFICATION_REFERENCE')
            """)
    boolean existsReferenceInContainersSubtrees(@Param("containerIds") Collection<UUID> containerIds);

    /**
     * @return those of {@code containerIds} (groups or composites) holding an unstashed modification reference,
     * directly or nested in any of their unstashed composite descendants
     */
    @NativeQuery("""
            WITH RECURSIVE descendants(root_id, id, type) AS (
                SELECT m.container_id, m.id, m.type
                  FROM modification m
                 WHERE m.container_id IN (:containerIds)
                   AND m.stashed = false
                   AND m.type IN ('COMPOSITE_MODIFICATION', 'MODIFICATION_REFERENCE')
                UNION ALL
                SELECT d.root_id, m.id, m.type
                  FROM modification m
                  JOIN descendants d ON m.container_id = d.id
                 WHERE d.type = 'COMPOSITE_MODIFICATION'
                   AND m.stashed = false
                   AND m.type IN ('COMPOSITE_MODIFICATION', 'MODIFICATION_REFERENCE')
            )
            SELECT DISTINCT CAST(root_id AS VARCHAR) FROM descendants WHERE type = 'MODIFICATION_REFERENCE'
            """)
    List<UUID> findContainersWithReferenceInSubtrees(@Param("containerIds") Collection<UUID> containerIds);

    /**
     * @return the groups holding at least one modification reference, at their root or nested in a composite at any depth.
     * The references of the composites held by no group (shared composites) are ignored.
     */
    @NativeQuery("""
            WITH RECURSIVE container_ancestors(id) AS (
                SELECT m.container_id
                  FROM modification_reference r
                  JOIN modification m ON m.id = r.id
                  JOIN modification_container c ON c.id = m.container_id
                UNION
                SELECT comp.container_id
                  FROM container_ancestors a
                  JOIN modification comp ON comp.id = a.id
            )
            SELECT DISTINCT CAST(a.id AS VARCHAR)
              FROM container_ancestors a
              JOIN modification_container c ON c.id = a.id AND c.type = 'GROUP'
            """)
    List<UUID> findGroupIdsWithReferences();
}
