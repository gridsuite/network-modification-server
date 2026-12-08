/*
  Copyright (c) 2025, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.elasticsearch;

import com.google.common.collect.Lists;
import org.gridsuite.modification.server.dto.elasticsearch.ModificationApplicationInfos;
import org.gridsuite.modification.server.entities.ModificationApplicationEntity;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.repositories.ModificationApplicationRepository;
import org.gridsuite.modification.server.repositories.ModificationRepository;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.stereotype.Service;

import java.util.List;
import java.util.UUID;

import static org.gridsuite.modification.server.utils.DatabaseConstants.SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE;
import static org.gridsuite.modification.server.utils.DatabaseConstants.SQL_SUB_MODIFICATION_SAVE_BATCH_SIZE;

/**
 * @author Kevin Le Saulnier <kevin.lesaulnier at rte-france.com>
 */
@Service
public class ModificationApplicationInfosService {
    private final ModificationApplicationInfosRepository modificationApplicationInfosRepository;
    private final ModificationApplicationRepository modificationApplicationRepository;
    private final ModificationRepository modificationRepository;
    @Value("${spring.data.elasticsearch.partition-size:10000}")
    private int partitionSize;
    @Value("${spring.data.elasticsearch.partition-size-for-deletion:2048}")
    public int partitionSizeForDeletion;

    public ModificationApplicationInfosService(ModificationApplicationInfosRepository modificationApplicationInfosRepository,
                                               ModificationApplicationRepository modificationApplicationRepository,
                                               ModificationRepository modificationRepository) {
        this.modificationApplicationInfosRepository = modificationApplicationInfosRepository;
        this.modificationApplicationRepository = modificationApplicationRepository;
        this.modificationRepository = modificationRepository;
    }

    public void addAll(List<ModificationApplicationInfos> modificationApplicationInfos) {
        Lists.partition(modificationApplicationInfos, SQL_SUB_MODIFICATION_SAVE_BATCH_SIZE)
            .parallelStream()
            .forEach(modificationApplicationInfosBatch ->
                modificationApplicationRepository.saveAll(modificationApplicationInfosBatch.stream()
                    .map(modificationInfo -> {
                        ModificationApplicationEntity newModificationApplicationEntity = ModificationApplicationEntity
                            .builder()
                            .networkUuid(modificationInfo.getNetworkUuid())
                            .createdEquipmentIds(modificationInfo.getCreatedEquipmentIds())
                            .modifiedEquipmentIds(modificationInfo.getModifiedEquipmentIds())
                            .deletedEquipmentIds(modificationInfo.getDeletedEquipmentIds())
                            .build();
                        newModificationApplicationEntity.setModification(
                            modificationRepository.getReferenceById(modificationInfo.getModificationUuid())
                        );
                        return newModificationApplicationEntity;
                    }).toList()));
        Lists.partition(modificationApplicationInfos, partitionSize)
            .parallelStream()
            .forEach(modificationApplicationInfosRepository::saveAll);
    }

    public void deleteAllByGroupUuidsAndNetworkUuid(List<UUID> groupUuids, UUID networkUuid) {
        Lists.partition(groupUuids, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).parallelStream().forEach(ids ->
            modificationApplicationRepository.deleteAllByNetworkUuidAndModificationContainerIdIn(networkUuid, ids));
        Lists.partition(groupUuids, partitionSizeForDeletion).parallelStream().forEach(ids ->
            modificationApplicationInfosRepository.deleteAllByNetworkUuidAndGroupUuidIn(networkUuid, ids));
    }

    public void deleteAllByGroupUuids(List<UUID> groupUuids) {
        Lists.partition(groupUuids, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).parallelStream()
            .forEach(modificationApplicationRepository::deleteAllByModificationContainerIdIn);
        Lists.partition(groupUuids, partitionSizeForDeletion).parallelStream()
            .forEach(modificationApplicationInfosRepository::deleteAllByGroupUuidIn);
    }

    public void copyUnsharedModificationApplicationInfos(UUID sharedModificationId, ModificationEntity copiedModification) {
        copyUnsharedModificationApplicationInfosToElasticsearch(sharedModificationId, copiedModification);
        copyUnsharedModificationApplicationEntitiesToDatabase(sharedModificationId, copiedModification);
    }

    private void copyUnsharedModificationApplicationInfosToElasticsearch(UUID sharedModificationId, ModificationEntity copiedModification) {
        List<ModificationApplicationInfos> modificationApplicationInfos = modificationApplicationInfosRepository.findByModificationUuid(sharedModificationId);
        List<ModificationApplicationInfos> copiedModificationApplicationInfos = modificationApplicationInfos.stream()
            .map(sharedModificationApplicationInfos -> new ModificationApplicationInfos(
                    copiedModification.getId(),
                    sharedModificationApplicationInfos.getNetworkUuid(),
                    sharedModificationApplicationInfos.getGroupUuid(),
                    sharedModificationApplicationInfos.getCreatedEquipmentIds(),
                    sharedModificationApplicationInfos.getModifiedEquipmentIds(),
                    sharedModificationApplicationInfos.getDeletedEquipmentIds()
            )).toList();
        modificationApplicationInfosRepository.saveAll(copiedModificationApplicationInfos);
    }

    private void copyUnsharedModificationApplicationEntitiesToDatabase(UUID sharedModificationId, ModificationEntity copiedModification) {
        List<ModificationApplicationEntity> modificationApplicationEntities = modificationApplicationRepository.findByModificationId(sharedModificationId);
        List<ModificationApplicationEntity> copiedModificationApplicationEntities = modificationApplicationEntities.stream()
            .map(sharedModificationApplicationEntity -> {
                ModificationApplicationEntity copiedModificationApplicationEntity = ModificationApplicationEntity
                    .builder()
                    .networkUuid(sharedModificationApplicationEntity.getNetworkUuid())
                    .createdEquipmentIds(sharedModificationApplicationEntity.getCreatedEquipmentIds())
                    .modifiedEquipmentIds(sharedModificationApplicationEntity.getModifiedEquipmentIds())
                    .deletedEquipmentIds(sharedModificationApplicationEntity.getDeletedEquipmentIds())
                    .build();
                copiedModificationApplicationEntity.setModification(
                        copiedModification
                );
                return copiedModificationApplicationEntity;
            }).toList();
        modificationApplicationRepository.saveAll(copiedModificationApplicationEntities);
    }

    public void deleteAllByModificationIds(List<UUID> modificationIds) {
        Lists.partition(modificationIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).parallelStream()
            .forEach(modificationApplicationRepository::deleteAllByModificationIdIn);
        Lists.partition(modificationIds, partitionSizeForDeletion).parallelStream()
            .forEach(modificationApplicationInfosRepository::deleteAllByModificationUuidIn);
    }

    public void deleteAll() {
        modificationApplicationRepository.deleteAll();
        modificationApplicationInfosRepository.deleteAll();
    }
}
