/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.repositories;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.common.collect.Lists;
import lombok.NonNull;
import lombok.SneakyThrows;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.collections4.ListUtils;
import org.apache.commons.collections4.SetUtils;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.CompositeModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.ModificationReferenceInfos;
import org.gridsuite.modification.dto.SublevelCountHolderInfos;
import org.gridsuite.modification.dto.tabular.LimitSetsTabularModificationInfos;
import org.gridsuite.modification.dto.tabular.TabularBaseInfos;
import org.gridsuite.modification.dto.tabular.TabularCreationInfos;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;
import org.gridsuite.modification.server.dto.*;
import org.gridsuite.modification.server.elasticsearch.ModificationApplicationInfosService;
import org.gridsuite.modification.server.entities.*;
import org.gridsuite.modification.server.entities.equipment.modification.EquipmentModificationEntity;
import org.gridsuite.modification.server.entities.tabular.TabularModificationsEntity;
import org.gridsuite.modification.server.entities.tabular.TabularPropertyEntity;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Repository;
import org.springframework.transaction.annotation.Transactional;

import java.util.*;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import static org.gridsuite.modification.server.error.ModificationBusinessErrorCode.*;
import static org.gridsuite.modification.server.utils.DatabaseConstants.SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE;
import static org.gridsuite.modification.server.utils.DatabaseConstants.SQL_SUB_MODIFICATION_WITH_LIMITSET_DELETION_BATCH_SIZE;
import static org.gridsuite.modification.server.utils.ModificationInfosUtils.contentOf;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@Repository
public class NetworkModificationRepository {

    /**
     * Two lists: the IDs of shared modifications and the IDs of all their children, however deep.
     */
    private record SharedModificationTrees(Set<UUID> sharedUuids, Set<UUID> childrenUuids) {
        Set<UUID> allUuids() {
            return SetUtils.union(sharedUuids, childrenUuids);
        }
    }

    private final ModificationGroupRepository modificationGroupRepository;

    private final ModificationRepository modificationRepository;

    private final LoadModificationRepository loadModificationRepository;
    private final GeneratorModificationRepository generatorModificationRepository;
    private final BatteryModificationRepository batteryModificationRepository;
    private final ShuntCompensatorModificationRepository shuntCompensatorModificationRepository;
    private final LineModificationRepository lineModificationRepository;
    private final TwoWindingsTransformerModificationRepository twoWindingsTransformerModificationRepository;
    private final SubstationModificationRepository substationModificationRepository;
    private final VoltageLevelModificationRepository voltageLevelModificationRepository;

    private final LoadCreationRepository loadCreationRepository;
    private final GeneratorCreationRepository generatorCreationRepository;
    private final BatteryCreationRepository batteryCreationRepository;
    private final ShuntCompensatorCreationRepository shuntCompensatorCreationRepository;
    private final CompositeModificationRepository compositeModificationRepository;

    private final TabularPropertyRepository tabularPropertyRepository;
    private final ModificationContainerRepository modificationContainerRepository;
    private final CompositeContainerRepository compositeContainerRepository;

    private final ModificationApplicationInfosService modificationApplicationInfosService;

    private static final Logger LOGGER = LoggerFactory.getLogger(NetworkModificationRepository.class);
    private static final String MODIFICATION_ID = "modificationId";
    private static final String CONTAINER_ID = "containerId";

    private final ObjectMapper mapper = new ObjectMapper();

    public NetworkModificationRepository(ModificationGroupRepository modificationGroupRepository,
                                         ModificationRepository modificationRepository,
                                         GeneratorCreationRepository generatorCreationRepository,
                                         BatteryCreationRepository batteryCreationRepository,
                                         LoadCreationRepository loadCreationRepository,
                                         ShuntCompensatorCreationRepository shuntCompensatorCreationRepository,
                                         GeneratorModificationRepository generatorModificationRepository,
                                         BatteryModificationRepository batteryModificationRepository,
                                         LoadModificationRepository loadModificationRepository,
                                         ShuntCompensatorModificationRepository shuntCompensatorModificationRepository,
                                         LineModificationRepository lineModificationRepository,
                                         TwoWindingsTransformerModificationRepository twoWindingsTransformerModificationRepository,
                                         SubstationModificationRepository substationModificationRepository,
                                         VoltageLevelModificationRepository voltageLevelModificationRepository,
                                         TabularPropertyRepository tabularPropertyRepository,
                                         CompositeModificationRepository compositeModificationRepository,
                                         CompositeContainerRepository compositeContainerRepository,
                                         ModificationContainerRepository modificationContainerRepository,
                                         ModificationApplicationInfosService modificationApplicationInfosService) {
        this.modificationGroupRepository = modificationGroupRepository;
        this.modificationRepository = modificationRepository;
        this.generatorCreationRepository = generatorCreationRepository;
        this.batteryCreationRepository = batteryCreationRepository;
        this.loadCreationRepository = loadCreationRepository;
        this.shuntCompensatorCreationRepository = shuntCompensatorCreationRepository;
        this.generatorModificationRepository = generatorModificationRepository;
        this.batteryModificationRepository = batteryModificationRepository;
        this.loadModificationRepository = loadModificationRepository;
        this.shuntCompensatorModificationRepository = shuntCompensatorModificationRepository;
        this.lineModificationRepository = lineModificationRepository;
        this.twoWindingsTransformerModificationRepository = twoWindingsTransformerModificationRepository;
        this.substationModificationRepository = substationModificationRepository;
        this.voltageLevelModificationRepository = voltageLevelModificationRepository;
        this.tabularPropertyRepository = tabularPropertyRepository;
        this.compositeModificationRepository = compositeModificationRepository;
        this.compositeContainerRepository = compositeContainerRepository;
        this.modificationContainerRepository = modificationContainerRepository;
        this.modificationApplicationInfosService = modificationApplicationInfosService;
    }

    private static NetworkModificationServerException getModificationContainerNotFoundException(UUID containerUuid, ModificationContainerType containerType) {
        String containerId = containerUuid.toString();
        String containerTypeName = containerType != null ? containerType.name() : "UNKNOWN";
        return new NetworkModificationServerException(MODIFICATION_CONTAINER_NOT_FOUND,
            String.format(MODIFICATION_CONTAINER_NOT_FOUND.messageTemplate(), containerId, containerTypeName),
            Map.of(CONTAINER_ID, containerId, "containerType", containerTypeName));
    }

    private NetworkModificationServerException getModificationNotFoundException(UUID modificationId) {
        return new NetworkModificationServerException(MODIFICATION_NOT_FOUND,
            String.format(MODIFICATION_NOT_FOUND.messageTemplate(), modificationId), Map.of(MODIFICATION_ID, modificationId.toString()));
    }

    public NetworkModificationServerException getSharedModificationNotFoundException(UUID sharedModificationId) {
        return new NetworkModificationServerException(SHARED_MODIFICATION_NOT_FOUND,
            String.format(SHARED_MODIFICATION_NOT_FOUND.messageTemplate(), sharedModificationId), Map.of(MODIFICATION_ID, sharedModificationId.toString()));
    }

    @Transactional // To have all the delete in the same transaction (atomic)
    public void deleteAll() {
        modificationApplicationInfosService.deleteAll();
        modificationRepository.deleteAll();
        compositeContainerRepository.deleteAll();
        modificationGroupRepository.deleteAll();
    }

    @Transactional // To have all create in the same transaction (atomic)
    // This method should be package-private and not used as API of the service as it uses ModificationEntity and
    // we want to encapsulate the use of Entity related objects to this service.
    // Nevertheless We have to keep it public for transactional annotation.
    public List<ModificationInfos> saveModifications(UUID groupUuid, List<ModificationEntity> modifications) {
        List<ModificationEntity> entities = saveModificationsNonTransactional(groupUuid, modifications);
        return entities.stream().map(ModificationEntity::toModificationInfos).toList();
    }

    @Transactional
    public List<ModificationInfos> saveModificationInfos(@NonNull UUID groupUuid, List<ModificationInfos> modifications, @NonNull Collection<String> rootNetworkTags) {
        List<ModificationEntity> entities = saveModificationInfosNonTransactional(groupUuid, modifications, rootNetworkTags);
        // We can't return input modifications directly because it wouldn't have the IDs coming from the saved entities
        return toModificationsInfosAlreadySaved(entities);
    }

    private List<ModificationEntity> saveModificationInfosNonTransactional(@NonNull UUID groupUuid, List<ModificationInfos> modifications,
                                                                           Collection<String> rootNetworkTags) {
        List<ModificationEntity> entities = modifications.stream().map(ModificationEntity::fromDTO).toList();
        // a copy may carry applicabilities of another study: they are forgotten, only those of the root networks of its new study are kept
        entities.forEach(entity -> retainTreeApplicabilities(entity, rootNetworkTags));
        setDefaultApplicabilitiesIfMissing(entities, rootNetworkTags);
        return saveModificationsNonTransactional(groupUuid, entities);
    }

    @Transactional
    public UUID createCompositeModificationByCopying(@NonNull String name, @NonNull List<UUID> modificationUuids, @NonNull Collection<String> rootNetworkTags, String description) {
        CompositeModificationInfos.CompositeModificationInfosBuilder<?, ?> compoBuilder = CompositeModificationInfos.builder().modificationsInfos(List.of()).name(name);
        if (description != null) {
            compoBuilder.description(description);
        }
        CompositeModificationEntity compositeEntity = (CompositeModificationEntity) ModificationEntity.fromDTO(compoBuilder.build());
        List<ModificationEntity> copyEntities = copyModificationsWithReferenceResolution(modificationUuids);
        // the copies only keep the applicabilities of the root networks of the study they are exported from, the others are forgotten
        copyEntities.forEach(copy -> retainTreeApplicabilities(copy, rootNetworkTags));
        loneComposite(copyEntities).ifPresentOrElse(loneComposite -> {
            // the new composite takes the place of the lone composite, so it takes its applicabilities too
            loneComposite.getApplicabilities().forEach(applicability ->
                compositeEntity.setApplicability(applicability.getRootNetworkTag(), applicability.getApplicable()));
            compositeEntity.setModifications(loneComposite.getModifications());
        }, () -> compositeEntity.setModifications(copyEntities));
        return modificationRepository.save(compositeEntity).getId();
    }

    /**
     * @return the modification references among the previous content, deleted
     */
    @Transactional
    public List<ModificationReferenceData> replaceCompositeModification(@NonNull UUID compositeUuid, @NonNull String name, String description, @NonNull List<UUID> modificationUuids) {
        CompositeModificationEntity compositeEntity = compositeModificationRepository.findById(compositeUuid)
                .orElseThrow(() -> getModificationNotFoundException(compositeUuid));

        List<ModificationEntity> copyEntities = copyAsCompositeContent(modificationUuids);

        Set<String> rootNetworkTags = compositeEntity.getRootNetworkTags();
        // copiesOf resolves every reference: no shared modification here
        copyEntities.forEach(copy -> setTreeDefaultApplicabilitiesIfMissing(copy, rootNetworkTags));
        List<ModificationEntity> previousModifications = compositeEntity.getModifications();
        compositeEntity.setModifications(copyEntities);
        ModificationMetadata.ModificationMetadataBuilder builder = ModificationMetadata.builder().name(name);
        if (description != null) {
            builder.description(description);
        }
        compositeEntity.updateNameAndDescription(builder.build());
        //Delete previously held modifications
        return deleteModifications(previousModifications);
    }

    @Transactional
    public void updateModificationNameAndDescription(@NonNull UUID modificationUuid, @NonNull ModificationMetadata modificationMetadata) {
        ModificationEntity modificationEntity = getModificationEntity(modificationUuid);
        if (modificationEntity.isReference()) {
            getReferencedModification((ModificationReferenceEntity) modificationEntity).updateNameAndDescription(modificationMetadata);
        } else {
            modificationEntity.updateNameAndDescription(modificationMetadata);
        }
    }

    private ModificationEntity getReferencedModification(ModificationReferenceEntity modificationReferenceEntity) {
        return modificationRepository.findById(modificationReferenceEntity.getReferencedId())
            .orElseThrow(() -> getSharedModificationNotFoundException(modificationReferenceEntity.getReferencedId()));
    }

    private List<ModificationEntity> saveModificationsNonTransactional(@NonNull UUID groupUuid, List<ModificationEntity> modifications) {
        int order = modificationRepository.countByContainerAndStashed(groupUuid, false);
        ModificationGroupEntity group = getOrCreateModificationGroup(groupUuid);
        for (ModificationEntity m : modifications) {
            group.addModification(m, order++);
        }
        // persisting composite leaves cascades their content (and its modification_container row)
        return modificationRepository.saveAll(modifications);
    }

    private UUID resolveOwningGroupId(AbstractModificationContainerEntity container) {
        var finalContainer = container;
        while (!finalContainer.isGroup()) {
            UUID parentId = modificationRepository.findCompositeContainerIdByModificationId(finalContainer.getId());
            if (parentId == null) {
                return null;
            }
            finalContainer = getContainer(new ModificationContainerInfos(parentId, ModificationContainerType.COMPOSITE));
        }
        return finalContainer.getId();
    }

    private void deleteStaleApplicationInfos(
            AbstractModificationContainerEntity source,
            AbstractModificationContainerEntity target,
            List<ModificationEntity> moved) {
        if (source != target) {
            UUID sourceGroup = resolveOwningGroupId(source);
            UUID targetGroup = resolveOwningGroupId(target);
            if (sourceGroup != null && !sourceGroup.equals(targetGroup)) {
                modificationApplicationInfosService.deleteAllByModificationIds(collectAllModificationUuids(moved));
            }
        }
    }

    @Transactional
    public List<ModificationInfos> moveModifications(
            @NonNull ModificationContainerInfos source,
            @NonNull ModificationContainerInfos target,
            @NonNull List<UUID> modificationUuids, UUID beforeModificationUuid) {
        return addApplicabilities(moveModificationsNonTransactional(source, target, modificationUuids, beforeModificationUuid).stream()
                .map(this::toModificationInfos).toList());
    }

    private List<ModificationEntity> moveModificationsNonTransactional(ModificationContainerInfos source, ModificationContainerInfos target,
                                                                       List<UUID> modificationUuids, UUID beforeModificationUuid) {
        var sourceContainer = getContainer(source);
        var targetContainer = getContainer(target);
        var moved = moveModificationsNonTransactional(sourceContainer, targetContainer, modificationUuids, beforeModificationUuid);
        // the moved modifications already are associated with the root networks of their study, but a composite may be
        // shared with other studies, whose root networks they must be associated with too
        if (targetContainer instanceof CompositeContainerEntity) {
            compositeModificationRepository.findById(targetContainer.getId())
                    .ifPresent(composite -> setDefaultApplicabilitiesIfMissing(moved, composite.getRootNetworkTags()));
        }
        deleteStaleApplicationInfos(sourceContainer, targetContainer, moved);
        return moved;
    }

    private List<ModificationEntity> moveModificationsNonTransactional(AbstractModificationContainerEntity sourceContainer, AbstractModificationContainerEntity targetContainer,
                                                                       List<UUID> modificationUuids, UUID beforeModificationUuid) {
        if (sourceContainer.getId().equals(targetContainer.getId())) {
            return sourceContainer.moveModifications(modificationUuids, beforeModificationUuid);
        }
        List<ModificationEntity> modificationsMoved = sourceContainer.removeModifications(modificationUuids);
        if (!modificationsMoved.isEmpty()) {
            targetContainer.insertModifications(modificationsMoved, beforeModificationUuid);
        }
        return modificationsMoved;
    }

    private List<UUID> collectAllModificationUuids(List<ModificationEntity> entities) {
        List<UUID> uuids = new ArrayList<>();
        for (ModificationEntity entity : entities) {
            uuids.add(entity.getId());
            if (entity instanceof CompositeModificationEntity composite) {
                uuids.addAll(collectAllModificationUuids(composite.getModifications()));
            }
        }
        return uuids;
    }

    public List<UUID> getModificationGroupsUuids() {
        return this.modificationGroupRepository.findAll().stream()
                .map(ModificationGroupEntity::getId)
                .collect(Collectors.toList());
    }

    /**
     * @param modificationNamesByOriginalUuid source composite uuids mapped with the name of their duplicate, null to keep the source name
     * @return the duplicated composite uuids mapped with their source uuid
     */
    @Transactional
    public Map<UUID, UUID> duplicateCompositeModifications(Map<UUID, String> modificationNamesByOriginalUuid) {
        List<ModificationEntity> originalEntities = modificationRepository.findAllById(modificationNamesByOriginalUuid.keySet());
        // findAllById does not keep the source uuids order, but
        // originalEntities, sourceInfos, copyEntities, newEntities have the same order.
        List<ModificationInfos> originalModificationsWithApplicabilities = toModificationsInfosWithApplicabilities(originalEntities);
        List<ModificationEntity> copyEntities = new ArrayList<>(originalModificationsWithApplicabilities.size());
        for (int i = 0; i < originalModificationsWithApplicabilities.size(); i++) {
            ModificationInfos copyInfos = originalModificationsWithApplicabilities.get(i);
            // the duplicate is created directly with its new name, if one is given
            String newName = modificationNamesByOriginalUuid.get(originalEntities.get(i).getId());
            if (newName != null) {
                copyInfos.setName(newName);
            }
            copyEntities.add(ModificationEntity.fromDTO(copyInfos));
        }
        List<ModificationEntity> newEntities = modificationRepository.saveAll(copyEntities);

        // Iterate through originalEntities and newEntities collections simultaneously to map sourceId -> newId
        Map<UUID, UUID> ids = new HashMap<>();
        Iterator<ModificationEntity> sourceIterator = originalEntities.iterator();
        Iterator<ModificationEntity> newIterator = newEntities.iterator();
        while (sourceIterator.hasNext() && newIterator.hasNext()) {
            ids.put(sourceIterator.next().getId(), newIterator.next().getId());
        }
        return ids;
    }

    @Transactional(readOnly = true)
    public List<ModificationInfos> getModifications(UUID containerUuid, boolean onlyMetadata) {
        return getModifications(containerUuid, onlyMetadata, StashedFilter.ALL);
    }

    /**
     * @param containerUuid a group or a composite modification
     * @return its modifications, and an empty list when the container does not exist
     */
    @Transactional(readOnly = true)
    public List<ModificationInfos> getModifications(UUID containerUuid, boolean onlyMetadata, StashedFilter stashedFilter) {
        return onlyMetadata
                ? getModificationsMetadata(containerUuid, stashedFilter)
                : getModificationsInfos(containerUuid, stashedFilter);
    }

    /**
     * The number of levels below a modification, the way the modification tree unfolds it:
     * the content of a composite, a reference standing for the composite it points to, at any level.
     *
     * @return how many levels the given content of a composite spans
     */
    private static int getSublevelCountIn(List<ModificationInfos> content) {
        return content.stream()
                .filter(modificationInfos -> !Boolean.TRUE.equals(modificationInfos.getStashed()))
                // one level for the child itself, plus its own sublevel count (0 for a plain modification)
                .mapToInt(modificationInfos -> 1 + sublevelCountOf(modificationInfos))
                .max()
                .orElse(0);
    }

    /**
     * @return the sublevel count the modification carries, 0 for a modification holding nothing
     */
    private static int sublevelCountOf(ModificationInfos modificationInfos) {
        return modificationInfos instanceof SublevelCountHolderInfos holder ? Objects.requireNonNullElse(holder.getSublevelCount(), 0) : 0;
    }

    /**
     * Computes the sublevel count of the given modifications and of everything they hold, from the tree they already
     * carry, and fills them with it.
     *
     * @return the modifications it was given, filled with their sublevel counts
     */
    private static List<ModificationInfos> addSublevelCounts(List<ModificationInfos> modificationsInfos) {
        modificationsInfos.forEach(NetworkModificationRepository::setSublevelCounts);
        return modificationsInfos;
    }

    /**
     * Sets the sublevel count of every composite and reference of the tree, from the bottom up: see
     * {@link #getSublevelCountIn}.
     */
    private static void setSublevelCounts(ModificationInfos modification) {
        List<ModificationInfos> content = contentOf(modification);
        content.forEach(NetworkModificationRepository::setSublevelCounts);
        if (modification instanceof CompositeModificationInfos composite) {
            composite.setSublevelCount(getSublevelCountIn(content));
        } else if (modification instanceof ModificationReferenceInfos reference) {
            // a reference stands for the composite it points to
            reference.setSublevelCount(sublevelCountOf(reference.getReferencedInfos()));
        }
    }

    /**
     * Reads the metadata of the modifications of the container as a tree: the children of a composite are its content,
     * and the child of a reference the shared modification it points to, at any depth. The stashed filter
     * applies to the root modifications of the container, a stashed modification is always left out of a content.
     * <p>
     * The whole tree is read in one query, filtered, then built.
     *
     * @return all the modifications of the container, including nested ones, or an empty list when it does not exist
     */
    private List<ModificationInfos> getModificationsMetadata(UUID containerUuid, StashedFilter stashedFilter) {
        Map<UUID, List<ModificationEntity>> childrenByContainer = new HashMap<>();
        modificationRepository.findAllChildrenMetadata(containerUuid, stashedFilter.toSql())
                .forEach(child -> childrenByContainer.computeIfAbsent(child.getContainerId(), _ -> new ArrayList<>())
                        .add(child.toModificationEntity()));

        List<ModificationEntity> rootModifications = childrenByContainer.getOrDefault(containerUuid, List.of());
        List<ModificationInfos> modificationsMetadata = (stashedFilter == StashedFilter.STASHED ? rootModifications.reversed() : rootModifications).stream()
                .map(modification -> toMetadataTreeNode(modification, childrenByContainer))
                .toList();

        addSublevelCounts(modificationsMetadata);
        addApplicabilities(modificationsMetadata);
        return modificationsMetadata;
    }

    /**
     * @return the metadata of the modification, with its children at any depth
     */
    private ModificationInfos toMetadataTreeNode(ModificationEntity modification, Map<UUID, List<ModificationEntity>> childrenByContainer) {
        List<ModificationEntity> children = childrenByContainer.getOrDefault(modification.getId(), List.of());
        if (ModificationType.COMPOSITE_MODIFICATION.name().equals(modification.getType())) {
            CompositeModificationInfos composite = loadCompositeModificationMetadata(modification);
            composite.setModificationsInfos(children.stream().map(child -> toMetadataTreeNode(child, childrenByContainer)).toList());
            return composite;
        }
        if (ModificationType.MODIFICATION_REFERENCE.name().equals(modification.getType())) {
            ModificationEntity shared = children.stream().findFirst()
                    .orElseThrow(() -> getSharedModificationNotFoundException(modification.getId()));
            // the message is the one of the shared modification
            return ModificationReferenceInfos.builder()
                    .uuid(modification.getId())
                    .date(modification.getDate())
                    .stashed(modification.getStashed())
                    .activated(modification.getActivated())
                    .description(shared.getDescription())
                    .messageType(shared.getMessageType())
                    .messageValues(shared.getMessageValues())
                    .referencedId(shared.getId())
                    .referencedInfos(toMetadataTreeNode(shared, childrenByContainer))
                    .build();
        }
        return modification.toModificationInfos();
    }

    public ModificationsSearchResult toSearchMetadata(ModificationEntity modificationEntity, List<String> impactedEquipmentIds,
                                                      Map<UUID, ModificationEntity> sharedModifications) {
        String messageType;
        String messageValues;
        if (modificationEntity instanceof ModificationReferenceEntity referenceEntity) {
            ModificationEntity sharedModification = sharedModifications.get(referenceEntity.getReferencedId());
            if (sharedModification == null) {
                throw getSharedModificationNotFoundException(referenceEntity.getReferencedId());
            }
            messageType = sharedModification.getMessageType();
            messageValues = sharedModification.getMessageValues();
        } else {
            messageType = modificationEntity.getMessageType();
            messageValues = modificationEntity.getMessageValues();
        }
        return ModificationsSearchResult.builder()
            .modificationUuid(modificationEntity.getId())
            .messageType(messageType)
            .messageValues(messageValues)
            .impactedEquipmentIds(impactedEquipmentIds)
            .build();
    }

    /**
     * @return the applicability per root network tag of each of the given modifications, in one query.
     * A reference gets the applicability of the shared modification it points to, which the query resolves.
     */
    private Map<UUID, Map<String, Boolean>> batchApplicabilities(List<UUID> uuids) {
        if (uuids.isEmpty()) {
            return Map.of();
        }
        Map<UUID, Map<String, Boolean>> applicabilities = new HashMap<>();
        modificationRepository.findApplicabilitiesByIdIn(uuids).forEach(applicability ->
            applicabilities.computeIfAbsent(applicability.modificationId(), _ -> new HashMap<>())
                .put(applicability.rootNetworkTag(), applicability.applicable()));
        return applicabilities;
    }

    private List<EquipmentModificationEntity> reorderModifications(List<? extends EquipmentModificationEntity> modifications, List<UUID> subModificationsOrderedUuids) {
        Map<UUID, EquipmentModificationEntity> modificationsMap = modifications.stream()
                .collect(Collectors.toMap(
                        ModificationEntity::getId,
                        Function.identity()
                ));
        return subModificationsOrderedUuids
                .stream()
                .map(modificationsMap::get)
                .toList();
    }

    private List<? extends EquipmentModificationEntity> loadTabularModificationSubEntities(List<UUID> subModificationsUuids, ModificationType modificationType) {
        List<? extends EquipmentModificationEntity> modifications;
        switch (modificationType) {
            case GENERATOR_CREATION -> {
                // load generator modifications with curvePoints
                modifications = generatorCreationRepository.findAllReactiveCapabilityCurvePointsByIdIn(subModificationsUuids).stream().toList();
                // load properties too, it uses hibernate first-level cache to fill them up directly in modifications
                generatorCreationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case BATTERY_CREATION -> {
                // load battery modifications with curvePoints
                modifications = batteryCreationRepository.findAllReactiveCapabilityCurvePointsByIdIn(subModificationsUuids).stream().toList();
                // load properties too, it uses hibernate first-level cache to fill them up directly in modifications
                batteryCreationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case LOAD_CREATION ->
                // load Load modifications with properties
                modifications = loadCreationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            case SHUNT_COMPENSATOR_CREATION ->
                // load MCS modifications with properties
                modifications = shuntCompensatorCreationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            case GENERATOR_MODIFICATION -> {
                // load generator modifications with curvePoints
                modifications = generatorModificationRepository.findAllReactiveCapabilityCurvePointsByIdIn(subModificationsUuids).stream().toList();
                // load properties too, it uses hibernate first-level cache to fill them up directly in modifications
                generatorModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case BATTERY_MODIFICATION -> {
                // load battery modifications with curvePoints
                modifications = batteryModificationRepository.findAllReactiveCapabilityCurvePointsByIdIn(subModificationsUuids).stream().toList();
                // load properties too, it uses hibernate first-level cache to fill them up directly in modifications
                batteryModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case LINE_MODIFICATION -> {
                // load line modifications with opLimitsGroups
                modifications = lineModificationRepository.findAllOperationalLimitsGroupsByIdIn(subModificationsUuids);
                // same with properties, it uses hibernate first-level cache to fill them up directly in modifications
                lineModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case TWO_WINDINGS_TRANSFORMER_MODIFICATION -> {
                // load 2wt modifications with opLimitsGroups
                modifications = twoWindingsTransformerModificationRepository.findAllOperationalLimitsGroupsByIdIn(subModificationsUuids);
                // same with properties, it uses hibernate first-level cache to fill them up directly in modifications
                twoWindingsTransformerModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            }
            case LOAD_MODIFICATION ->
                // load Load modifications with properties
                modifications = loadModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            case SUBSTATION_MODIFICATION ->
                // load substation modifications with properties
                modifications = substationModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            case VOLTAGE_LEVEL_MODIFICATION ->
                // load VL modifications with properties
                modifications = voltageLevelModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            case SHUNT_COMPENSATOR_MODIFICATION ->
                // load MCS modifications with properties
                modifications = shuntCompensatorModificationRepository.findAllPropertiesByIdIn(subModificationsUuids);
            default ->
                throw new UnsupportedOperationException(String.format("No sub-modifications loading for modification type: %s", modificationType));
        }
        return modifications;
    }

    private TabularBaseInfos loadTabularModification(TabularModificationsEntity tabularEntity) {
        // fetch embedded modifications uuids only
        List<UUID> subModificationsUuids = modificationRepository.findSubModificationIdsByTabularModificationIdOrderByModificationsOrder(tabularEntity.getId());
        // optimized entities full loading, per type
        List<? extends EquipmentModificationEntity> modifications = loadTabularModificationSubEntities(subModificationsUuids, tabularEntity.getModificationType());
        // re-order the list of entities based on the ordered list of IDs
        List<EquipmentModificationEntity> orderedModifications = reorderModifications(modifications, subModificationsUuids);
        var builder = switch (ModificationType.valueOf(tabularEntity.getType())) {
            case ModificationType.TABULAR_CREATION -> TabularCreationInfos.builder();
            case ModificationType.LIMIT_SETS_TABULAR_MODIFICATION -> LimitSetsTabularModificationInfos.builder();
            default -> TabularModificationInfos.builder();
        };
        return builder.uuid(tabularEntity.getId())
                .date(tabularEntity.getDate())
                .stashed(tabularEntity.getStashed())
                .activated(tabularEntity.getActivated())
                .description(tabularEntity.getDescription())
                .modificationType(tabularEntity.getModificationType())
                .modifications(orderedModifications.stream().map(ModificationEntity::toModificationInfos).toList())
                .properties(CollectionUtils.isEmpty(tabularEntity.getProperties()) ? null : tabularEntity.getProperties().stream()
                        .map(TabularPropertyEntity::toInfos)
                        .toList())
                .csvFilename(tabularEntity.getCsvFilename())
                .build();
    }

    private void prefetchCompositeSubTrees(List<ModificationEntity> modificationEntities) {
        List<UUID> rootCompositeUuids = modificationEntities.stream()
                .filter(CompositeModificationEntity.class::isInstance)
                .map(ModificationEntity::getId)
                .distinct()
                .toList();
        if (rootCompositeUuids.isEmpty()) {
            return;
        }
        // Constant query count for all the subtrees: one recursive CTE + one fetch-join load.
        List<UUID> compositeUuids = new ArrayList<>(modificationRepository.findOnlyCompositeChildrenUuids(rootCompositeUuids));
        compositeUuids.addAll(rootCompositeUuids);
        modificationRepository.findAllCompositesWithModificationsByIdIn(compositeUuids);
    }

    /**
     * Loads, level by level, what converting the given modifications reaches, so that the conversion then finds it in
     * the persistence context: the content of their composites and the shared modifications their references point
     * to, then the content of those and the shared modifications they point to in turn, and so on.
     */
    private void prefetchContents(List<ModificationEntity> modificationEntities) {
        Set<UUID> prefetchedUuids = new HashSet<>();
        List<ModificationEntity> toPrefetch = modificationEntities;
        while (!toPrefetch.isEmpty()) {
            prefetchCompositeSubTrees(toPrefetch);
            // we update prefetchedUuids
            toPrefetch.forEach(modificationEntity -> prefetchedUuids.add(modificationEntity.getId()));
            // we look for references
            List<UUID> referencedUuids = toPrefetch.stream()
                    .flatMap(NetworkModificationRepository::referencesIn)
                    .map(ModificationReferenceEntity::getReferencedId)
                    .filter(Predicate.not(prefetchedUuids::contains))
                    .distinct()
                    .toList();
            // if we find references, we continue
            toPrefetch = referencedUuids.isEmpty() ? List.of() : modificationRepository.findAllByIdIn(referencedUuids);
        }
    }

    /**
     * @return the given modification if it is a reference, otherwise the references its composite holds at any depth
     */
    private static Stream<ModificationReferenceEntity> referencesIn(ModificationEntity modificationEntity) {
        if (modificationEntity instanceof ModificationReferenceEntity referenceEntity) {
            return Stream.of(referenceEntity);
        }
        if (modificationEntity instanceof CompositeModificationEntity compositeEntity) {
            return compositeEntity.getModifications().stream().flatMap(NetworkModificationRepository::referencesIn);
        }
        return Stream.empty();
    }

    private CompositeModificationInfos loadCompositeModification(CompositeModificationEntity compositeEntity) {
        List<ModificationInfos> content = compositeEntity.getModifications().stream()
                .map(this::toModificationInfos)
                .toList();
        return CompositeModificationInfos.builder()
                .name(compositeEntity.getName())
                .activated(compositeEntity.getActivated())
                .description(compositeEntity.getDescription())
                .date(compositeEntity.getDate())
                .uuid(compositeEntity.getId())
                .stashed(compositeEntity.getStashed())
                .modificationsInfos(content)
                .sublevelCount(getSublevelCountIn(content))
                .build();
    }

    private CompositeModificationInfos loadCompositeModificationMetadata(ModificationEntity compositeEntity) {
        return CompositeModificationInfos.builder()
                .activated(compositeEntity.getActivated())
                .description(compositeEntity.getDescription())
                .date(compositeEntity.getDate())
                .uuid(compositeEntity.getId())
                .stashed(compositeEntity.getStashed())
                .messageType(compositeEntity.getMessageType())
                .messageValues(compositeEntity.getMessageValues())
                .build();
    }

    private ModificationReferenceInfos loadModificationReference(ModificationReferenceEntity referenceEntity) {
        // prefetched beforehand, the shared modification is read from the persistence context
        ModificationEntity referencedEntity = getReferencedModification(referenceEntity);
        ModificationInfos refInfos = toModificationInfos(referencedEntity);
        if (refInfos instanceof CompositeModificationInfos composite && composite.getModificationsInfos() != null) {
            composite.getModificationsInfos().forEach(this::initModificationMessage);
        }
        ModificationReferenceInfos modificationReferenceInfos = referenceEntity.toModificationInfos();
        modificationReferenceInfos.setReferencedInfos(refInfos);
        // a reference stands for the composite it points to
        modificationReferenceInfos.setSublevelCount(sublevelCountOf(refInfos));
        return modificationReferenceInfos;
    }

    @SneakyThrows
    private void initModificationMessage(ModificationInfos modificationInfos) {
        if (modificationInfos.getMessageType() == null) {
            modificationInfos.setMessageType(modificationInfos.getType().name());
        }
        if (modificationInfos.getMessageValues() == null) {
            modificationInfos.setMessageValues(mapper.writeValueAsString(modificationInfos.getMapMessageValues()));
        }
    }

    private static ModificationInfos resolveNestedModificationReferences(ModificationInfos infos) {
        if (infos instanceof CompositeModificationInfos composite && composite.getModificationsInfos() != null) {
            composite.setModificationsInfos(composite.getModificationsInfos().stream()
                    .map(NetworkModificationRepository::resolveModificationReference)
                    .map(NetworkModificationRepository::resolveNestedModificationReferences)
                    .toList());
        }
        return infos;
    }

    /**
     * @return the modification itself or, for a reference, the shared modification it points to, given the
     * reference's own description
     */
    private static ModificationInfos resolveModificationReference(ModificationInfos content) {
        if (!(content instanceof ModificationReferenceInfos reference)) {
            return content;
        }
        ModificationInfos referenced = reference.getReferencedInfos();
        if (reference.getDescription() != null && !reference.getDescription().isBlank()) {
            referenced.setDescription(reference.getDescription());
        }
        return referenced;
    }

    /**
     * @return copies of the modifications, to be used as the content of a composite; a lone composite is not
     * wrapped in another one, its own content is copied instead
     */
    private List<ModificationEntity> copyAsCompositeContent(List<UUID> modificationUuids) {
        List<ModificationEntity> copies = copyModificationsWithReferenceResolution(modificationUuids);
        return loneComposite(copies).map(CompositeModificationEntity::getModifications).orElse(copies);
    }

    /**
     * @return the composite when it is the only one of the copies: it is not wrapped in another composite
     */
    private static Optional<CompositeModificationEntity> loneComposite(List<ModificationEntity> copies) {
        return copies.size() == 1 && copies.getFirst() instanceof CompositeModificationEntity loneComposite
            ? Optional.of(loneComposite)
            : Optional.empty();
    }

    /**
     * Clone each selected modification so it can be stored inside a composite, keeping the caller-specified order
     * and duplicates: each occurrence gets its own fresh clone, its applicabilities included.
     */
    private List<ModificationEntity> copyModificationsWithReferenceResolution(List<UUID> modificationUuids) {
        List<ModificationEntity> modificationsToCopy = modificationUuids.stream()
                .map(getModificationEntities(modificationUuids.stream().distinct().toList(), true).stream()
                        .collect(Collectors.toMap(ModificationEntity::getId, Function.identity()))::get)
                .toList();

        // Substitute modification references with the modifications they point to, so the copy never holds a reference
        Map<UUID, ModificationInfos> infosBySourceUuid = toModificationsInfosWithApplicabilities(getApplicabilityHolders(modificationsToCopy).stream().distinct().toList()).stream()
                .map(NetworkModificationRepository::resolveNestedModificationReferences)
                .collect(Collectors.toMap(ModificationInfos::getUuid, Function.identity()));

        return modificationsToCopy.stream().map(entity -> copyModificationWithReferenceResolution(entity, infosBySourceUuid)).toList();
    }

    /**
     * @return a fresh clone of the modification, built from its source infos; when the modification is a
     * reference, its own description is carried onto the clone, as it lives on the reference, not on the shared one
     */
    private static ModificationEntity copyModificationWithReferenceResolution(ModificationEntity entity, Map<UUID, ModificationInfos> infosBySourceUuid) {
        ModificationEntity clone = ModificationEntity.fromDTO(infosBySourceUuid.get(resolveReferenceUuid(entity)));
        if (entity instanceof ModificationReferenceEntity reference && reference.getDescription() != null && !reference.getDescription().isBlank()) {
            clone.setDescription(reference.getDescription());
        }
        return clone;
    }

    private static UUID resolveReferenceUuid(ModificationEntity entity) {
        return entity instanceof ModificationReferenceEntity reference ? reference.getReferencedId() : entity.getId();
    }

    /**
     * Reads the applicability of the given modifications and of everything they hold in one query, and fills them
     * with it.
     *
     *  @return the modifications it was given, filled with their applicabilities
     */
    private List<ModificationInfos> addApplicabilities(List<ModificationInfos> modificationsInfos) {
        List<UUID> uuids = new ArrayList<>();
        modificationsInfos.forEach(infos -> collectNestedUuids(infos, uuids));
        Map<UUID, Map<String, Boolean>> applicabilities = batchApplicabilities(uuids);
        modificationsInfos.forEach(infos -> setApplicabilities(infos, applicabilities));
        return modificationsInfos;
    }

    /**
     * Converts modifications just saved, whose whole tree is therefore already in memory: nothing is read from the
     * database but their applicabilities. For modifications read from the database, see
     * {@link #toModificationsInfosWithApplicabilities(List)}, which avoids loading their content lazily.
     *
     * @return the infos of the given modifications, in the same order, filled with their applicabilities
     */
    private List<ModificationInfos> toModificationsInfosAlreadySaved(List<ModificationEntity> modificationEntities) {
        return addApplicabilities(modificationEntities.stream().map(ModificationEntity::toModificationInfos).toList());
    }

    private static void collectNestedUuids(ModificationInfos modificationInfos, List<UUID> uuids) {
        uuids.add(modificationInfos.getUuid());
        contentOf(modificationInfos).forEach(content -> collectNestedUuids(content, uuids));
    }

    private static void setApplicabilities(ModificationInfos modificationInfos, Map<UUID, Map<String, Boolean>> applicabilities) {
        modificationInfos.setApplicabilityByRootNetworkTag(applicabilityOf(modificationInfos.getUuid(), applicabilities));
        contentOf(modificationInfos).forEach(content -> setApplicabilities(content, applicabilities));
    }

    /**
     * @return the applicability read for that modification, an empty one rather than null when the batch holds none
     */
    private static Map<String, Boolean> applicabilityOf(UUID modificationUuid, Map<UUID, Map<String, Boolean>> applicabilities) {
        return applicabilities.getOrDefault(modificationUuid, Map.of());
    }

    /**
     * Converts the given modification with {@link #toModificationsInfosWithApplicabilities(List)}.
     *
     * @return the infos of the given modification, with its applicabilities
     */
    private ModificationInfos toModificationsInfosWithApplicabilities(ModificationEntity modificationEntity) {
        return toModificationsInfosWithApplicabilities(List.of(modificationEntity)).getFirst();
    }

    /**
     * Converts the given modifications with {@link #toModificationsInfos(List)}, then fills them with their
     * applicabilities: see {@link #addApplicabilities}.
     *
     * @return the infos of the given modifications, in the same order, with their applicabilities
     */
    private List<ModificationInfos> toModificationsInfosWithApplicabilities(List<ModificationEntity> modificationEntities) {
        return addApplicabilities(toModificationsInfos(modificationEntities));
    }

    /**
     * Converts the given modifications with {@link #toModificationInfos(ModificationEntity)}, once
     * {@link #prefetchContents} has loaded what they hold.
     *
     * @return the infos of the given modifications, in the same order, without applicabilities
     */
    private List<ModificationInfos> toModificationsInfos(List<ModificationEntity> modificationEntities) {
        prefetchContents(modificationEntities);
        return modificationEntities.stream().map(this::toModificationInfos).toList();
    }

    /**
     * Converts the given modification, relying on {@link #prefetchContents} to have loaded what it holds.
     *
     * @return the infos of the given modification, without applicabilities
     */
    private ModificationInfos toModificationInfos(ModificationEntity modificationEntity) {
        if (modificationEntity instanceof CompositeModificationEntity compositeEntity) {
            return loadCompositeModification(compositeEntity);
        }
        if (modificationEntity instanceof TabularModificationsEntity tabularEntity) {
            return loadTabularModification(tabularEntity);
        }
        if (modificationEntity instanceof ModificationReferenceEntity referenceEntity) {
            return loadModificationReference(referenceEntity);
        }
        return modificationEntity.toModificationInfos();
    }

    @Transactional(readOnly = true)
    public List<ModificationInfos> getActiveModifications(UUID groupUuid, String rootNetworkTag) {
        // the applicator filters on the tag again: this only avoids loading the modifications it would drop
        List<ModificationEntity> modificationsEntities = modificationRepository.findAllActiveModificationsByContainerId(groupUuid, rootNetworkTag);
        return toModificationsInfosWithApplicabilities(modificationsEntities);
    }

    /**
     * @return the modifications of the group or the composite content with the given uuid, none when it does not exist
     */
    private List<ModificationInfos> getModificationsInfos(UUID containerUuid, StashedFilter stashedFilter) {
        return modificationContainerRepository.findById(containerUuid)
                .map(container -> getModificationsInfos(container, stashedFilter))
                .orElse(List.of());
    }

    private List<ModificationInfos> getModificationsInfos(AbstractModificationContainerEntity container, StashedFilter stashedFilter) {
        return toModificationsInfosWithApplicabilities(container.getModifications().stream()
                .filter(Objects::nonNull)
                .filter(m -> stashedFilter.accepts(m.getStashed()))
                .toList());
    }

    @Transactional(readOnly = true)
    public ModificationInfos getModificationInfo(UUID modificationUuid) {
        return getModificationInfoNonTransactional(modificationUuid);
    }

    private ModificationInfos getModificationInfoNonTransactional(UUID modificationUuid) {
        return toModificationsInfosWithApplicabilities(getModificationEntity(modificationUuid));
    }

    @Transactional(readOnly = true)
    public ModificationInfos getModificationInfos(UUID modificationUuid) {
        return toModificationsInfos(List.of(getModificationEntity(modificationUuid))).getFirst();
    }

    @Transactional(readOnly = true)
    public List<ModificationInfos> getStandaloneModificationsInfos(List<UUID> modificationUuids, boolean errorOnModificationNotFound) {
        return toModificationsInfos(getModificationEntities(modificationUuids, errorOnModificationNotFound));
    }

    public List<ModificationEntity> getModificationEntities(List<UUID> modificationUuids, boolean errorOnModificationNotFound) {
        List<ModificationEntity> foundModifications = modificationRepository.findAllById(modificationUuids);
        if (errorOnModificationNotFound && foundModifications.size() != modificationUuids.size()) {
            throw new NetworkModificationServerException(MODIFICATIONS_NOT_FOUND,
                    String.format("Some of these modifications %s were not found", modificationUuids),
                    Map.of("ids", modificationUuids));
        }
        return foundModifications;
    }

    /**
     * @return the given modifications, their applicabilities loaded with them
     * @throws NetworkModificationServerException if one of them does not exist
     */
    private List<ModificationEntity> getModificationEntitiesWithApplicabilities(List<UUID> modificationUuids) {
        List<ModificationEntity> entities = modificationRepository.findAllWithApplicabilitiesByIdIn(modificationUuids);
        if (entities.size() != modificationUuids.size()) {
            throw new NetworkModificationServerException(MODIFICATIONS_NOT_FOUND,
                    String.format("Some of these modifications %s were not found", modificationUuids),
                    Map.of("ids", modificationUuids));
        }
        return entities;
    }

    public ModificationEntity getModificationEntity(UUID modificationUuid) {
        return modificationRepository
                .findById(modificationUuid)
                .orElseThrow(() -> getModificationNotFoundException(modificationUuid));
    }

    /**
     * @return the modification references among the deleted modifications, keyed by the group they were deleted from
     */
    @Transactional
    public Map<UUID, List<ModificationReferenceData>> deleteModificationGroups(List<UUID> groupUuids) {
        modificationApplicationInfosService.deleteAllByGroupUuids(groupUuids);

        List<ModificationGroupEntity> groupEntities = getModificationGroups(groupUuids);

        // the group of each modification, composites content included, read before their deletion
        Map<UUID, UUID> groupByModification = new HashMap<>();
        groupEntities.forEach(groupEntity -> withCompositesContent(groupEntity.getModifications())
                .forEach(modification -> groupByModification.put(modification.getId(), groupEntity.getId())));
        List<ModificationReferenceData> deletedReferences =
            deleteModifications(groupEntities.stream().flatMap(groupEntity -> groupEntity.getModifications().stream()).toList());

        // deleting the group deletes its modification_container row (JOINED subtype delete)
        modificationGroupRepository.deleteAll(groupEntities);

        return deletedReferences.stream()
                .collect(Collectors.groupingBy(reference -> groupByModification.get(reference.modificationUuid())));
    }

    /**
     * @return the modification references among the deleted modifications
     */
    @Transactional // To have the find and delete in the same transaction (atomic)
    public List<ModificationReferenceData> deleteModifications(@NonNull Collection<UUID> uuids) {
        return deleteModifications(modificationRepository.findAllById(uuids));
    }

    @Transactional
    public List<ModificationReferenceData> unshareModification(@NonNull UUID referenceModificationUuid) {
        ModificationEntity referenceEntity = modificationRepository.findById(referenceModificationUuid)
                .orElseThrow(() -> getModificationNotFoundException(referenceModificationUuid));
        if (!referenceEntity.getType().equals(ModificationType.MODIFICATION_REFERENCE.name())) {
            // Only a reference modification may be unshared
            throw new NetworkModificationServerException(MODIFICATION_BAD_TYPE,
                String.format(MODIFICATION_BAD_TYPE.messageTemplate(), referenceModificationUuid, referenceEntity.getType(), ModificationType.MODIFICATION_REFERENCE),
                Map.of(MODIFICATION_ID, referenceModificationUuid.toString(), "modificationType", referenceEntity.getType(), "expectedModificationType", ModificationType.MODIFICATION_REFERENCE));
        }

        // copy referenced modification
        ModificationInfos referencedCompositeInfos = getModificationInfoNonTransactional(((ModificationReferenceEntity) referenceEntity).getReferencedId());
        ModificationEntity copiedComposite = ModificationEntity.fromDTO(referencedCompositeInfos);

        // put the new copied composite and delete the reference
        AbstractModificationContainerEntity containerEntity = referenceEntity.getContainer();
        containerEntity.addModification(copiedComposite, referenceEntity.getModificationsOrder());
        ModificationEntity copiedModification = modificationRepository.save(copiedComposite);
        // copy the unshare modification info to elasticsearch
        modificationApplicationInfosService.unshareModificationApplication(referenceEntity.getId(), copiedModification);
        return deleteModifications(List.of(referenceEntity));
    }

    private ModificationGroupEntity getModificationGroup(UUID groupUuid) {
        return this.modificationGroupRepository.findById(groupUuid)
            .orElseThrow(() -> getModificationContainerNotFoundException(groupUuid, ModificationContainerType.GROUP));
    }

    private List<ModificationGroupEntity> getModificationGroups(List<UUID> groupUuids) {
        return this.modificationGroupRepository.findAllById(groupUuids);
    }

    public void assertContainerExists(UUID containerUuid) {
        if (!modificationContainerRepository.existsById(containerUuid)) {
            throw getModificationContainerNotFoundException(containerUuid, null);
        }
    }

    private AbstractModificationContainerEntity getModificationContainer(UUID containerUuid) {
        return modificationContainerRepository.findById(containerUuid)
            .orElseThrow(() -> getModificationContainerNotFoundException(containerUuid, null));
    }

    private ModificationGroupEntity getOrCreateModificationGroup(UUID groupUuid) {
        return this.modificationGroupRepository.findById(groupUuid)
                .orElseGet(
                        () -> modificationGroupRepository.save(new ModificationGroupEntity(groupUuid)));
    }

    @Transactional(readOnly = true)
    public Integer getModificationsCount(@NonNull UUID groupUuid, boolean stashed) {
        return getModificationsCountNonTransactional(groupUuid, stashed);
    }

    private Integer getModificationsCountNonTransactional(UUID groupUuid, boolean stashed) {
        return modificationRepository.countByContainerAndStashed(groupUuid, stashed);
    }

    private List<ModificationInfos> getModificationsInfosInGivenOrder(List<UUID> uuids) {
        // Spring-data findAllById doc says: the order of elements in the result is not guaranteed
        Map<UUID, ModificationEntity> entities = modificationRepository.findAllById(uuids)
                .stream()
                .collect(Collectors.toMap(
                        ModificationEntity::getId,
                        Function.identity()
                ));
        return toModificationsInfosWithApplicabilities(uuids.stream().map(entities::get).filter(Objects::nonNull).toList());
    }

    @Transactional(readOnly = true)
    public List<UUID> getAllChildrenUuids(@NonNull List<UUID> compositeUuids) {
        return compositeUuids.stream().flatMap(uuid -> modificationRepository.findAllChildrenUuids(uuid).stream()).toList();
    }

    @Transactional(readOnly = true)
    public List<ModificationInfos> getCompositeModificationsInfos(@NonNull List<UUID> compositeUuids) {
        return toModificationsInfosWithApplicabilities(compositeUuids.stream()
                .flatMap(uuid -> modificationRepository.findAllByContainer(uuid).stream())
                .toList());
    }

    /**
     * @return distinct referenced ancestor composite modification uuids of the given modifications, closest first;
     *         empty if none of them is nested in a referenced composite
     */
    @Transactional(readOnly = true)
    public List<UUID> getAllReferencedModificationAncestorsUuids(@NonNull Collection<UUID> modificationUuids) {
        if (modificationUuids.isEmpty()) {
            return List.of();
        }
        return modificationRepository.findAllReferencedModificationAncestorsUuids(modificationUuids);
    }

    /**
     * @return true if {@code modificationUuid} is referenced by at least one modification reference
     */
    @Transactional(readOnly = true)
    public boolean isModificationReferenced(@NonNull UUID modificationUuid) {
        return modificationRepository.isModificationReferenced(modificationUuid);
    }

    /**
     * @return ReferenceData : modification and elementUuid of the referenced modification -> Uuid of the composite containing the reference, null if the modification reference is at the root level
     */
    @Transactional
    public List<ModificationReferenceData> getModificationsReferences(@NonNull List<UUID> initialModificationUuids, boolean withChildren) {
        return getModificationsReferencesNonTransactional(initialModificationUuids, withChildren);
    }

    private List<ModificationReferenceData> getModificationsReferencesNonTransactional(List<UUID> initialModificationUuids, boolean withChildren) {
        if (initialModificationUuids.isEmpty()) {
            return List.of();
        }
        List<UUID> modificationUuids = new ArrayList<>(initialModificationUuids);
        if (withChildren) {
            modificationUuids.addAll(modificationRepository.findAllDescendantModificationIdsByContainerIds(modificationUuids));
        }
        return modificationRepository.findModificationReferenceDataByIdIn(modificationUuids);
    }

    @Transactional
    public void stashNetworkModifications(@NonNull List<UUID> modificationUuids, int stashedModificationCount) {
        stashNetworkModificationsNonTransactional(modificationUuids, stashedModificationCount);
    }

    private void stashNetworkModificationsNonTransactional(List<UUID> modificationUuids, int stashedModificationCount) {
        int stashModificationOrder = -stashedModificationCount - 1;
        List<ModificationEntity> modificationEntities = getModificationEntitiesInOrder(modificationUuids);
        for (ModificationEntity modificationEntity : modificationEntities) {
            modificationEntity.setStashed(true);
            modificationEntity.setModificationsOrder(stashModificationOrder--);
        }
        this.modificationRepository.saveAll(modificationEntities);
    }

    @Transactional
    public List<ModificationReferenceData> stashNetworkModifications(@NonNull UUID groupUuid, @NonNull List<UUID> modificationUuids) {
        List<ModificationReferenceData> deletedReferences = deleteReferences(getModificationsReferencesNonTransactional(modificationUuids, true));
        Set<UUID> deletedReferenceUuids = deletedReferences.stream().map(ModificationReferenceData::modificationUuid).collect(Collectors.toSet());
        List<UUID> modificationUuidsToStash = modificationUuids.stream().filter(uuid -> !deletedReferenceUuids.contains(uuid)).toList();
        moveCompositeChildrenToGroup(groupUuid, modificationUuidsToStash);
        stashNetworkModificationsNonTransactional(modificationUuidsToStash, getModificationsCountNonTransactional(groupUuid, true));
        return deletedReferences;
    }

    /**
     * Stashed modifications live at the root of their group: those nested in a composite are moved out first,
     * one move per composite.
     */
    private void moveCompositeChildrenToGroup(UUID groupUuid, List<UUID> modificationUuids) {
        if (modificationUuids.isEmpty()) {
            return;
        }
        // one query for the whole list
        Map<UUID, UUID> compositeByModification = modificationRepository.findCompositeContainersByModificationIdIn(modificationUuids).stream()
                .collect(Collectors.toMap(c -> UUID.fromString(c.getId()), c -> UUID.fromString(c.getContainerId())));
        // a move takes a source container, so they are gathered by the composites holding the modifications
        Map<UUID, List<UUID>> modificationsByComposite = modificationUuids.stream()
                .filter(compositeByModification::containsKey)
                .collect(Collectors.groupingBy(compositeByModification::get));
        modificationsByComposite.forEach((compositeUuid, modUuids) -> moveModificationsNonTransactional(
                new ModificationContainerInfos(compositeUuid, ModificationContainerType.COMPOSITE),
                new ModificationContainerInfos(groupUuid, ModificationContainerType.GROUP),
                modUuids, null));
    }

    /**
     * @return the deleted references
     */
    @Transactional
    public List<ModificationReferenceData> deleteModificationReferences(@NonNull UUID groupUuid) {
        List<UUID> modificationUuids = modificationRepository.findAllDescendantModificationIdsByContainerIds(List.of(groupUuid));
        return deleteReferences(getModificationsReferencesNonTransactional(modificationUuids, false));
    }

    private List<ModificationReferenceData> deleteReferences(List<ModificationReferenceData> references) {
        return deleteModifications(modificationRepository.findAllById(references.stream().map(ModificationReferenceData::modificationUuid).toList()));
    }

    /**
     * @return the given modifications, read in one query, in the order they were asked for — the order the
     * stash gives them
     * @throws NetworkModificationServerException when one of them does not exist
     */
    private List<ModificationEntity> getModificationEntitiesInOrder(List<UUID> modificationUuids) {
        if (modificationUuids.isEmpty()) {
            return List.of();
        }
        Map<UUID, ModificationEntity> entitiesByUuid = modificationRepository.findAllByIdIn(modificationUuids).stream()
                .collect(Collectors.toMap(ModificationEntity::getId, Function.identity()));
        return modificationUuids.stream()
                .map(modificationUuid -> Optional.ofNullable(entitiesByUuid.get(modificationUuid))
                        .orElseThrow(() -> getModificationNotFoundException(modificationUuid)))
                .toList();
    }

    @Transactional
    public void reorderNetworkModifications(UUID groupId, Boolean stashed) {
        List<ModificationEntity> entities = this.modificationRepository.findAllByContainerId(groupId, stashed);
        if (!entities.isEmpty()) {
            if (Boolean.TRUE.equals(stashed)) {
                IntStream.range(1, entities.size() + 1)
                        .forEach(i -> entities.get(i - 1).setModificationsOrder(-i));
            } else {
                IntStream.range(0, entities.size())
                        .forEach(i -> entities.get(i).setModificationsOrder(i));
            }
        }
        this.modificationRepository.saveAll(entities);
    }

    @Transactional
    public void restoreNetworkModifications(@NonNull List<UUID> modificationUuids, int unstashedSize) {
        int modificationOrder = unstashedSize;
        List<ModificationEntity> modifications = modificationRepository.findAllByIdInReverse(modificationUuids);
        if (modifications.size() != modificationUuids.size()) {
            throw new NetworkModificationServerException(MODIFICATIONS_NOT_FOUND,
                String.format("Some of these modifications %s (to be restored) were not found", modificationUuids),
                Map.of("ids", modificationUuids));
        }
        for (ModificationEntity modification : modifications) {
            modification.setStashed(false);
            modification.setModificationsOrder(modificationOrder++);
        }
        this.modificationRepository.saveAll(modifications);
    }

    @Transactional
    public void updateModificationActivation(@NonNull List<UUID> modificationUuids, boolean active) {
        modificationRepository.findAllByIdIn(modificationUuids).forEach(m -> m.setActivated(active));
    }

    /**
     * Sets the applicability of the given modifications, and of them only: a composite among them keeps the
     * applicabilities of its content untouched, as a composite and what it holds each carry their own state.
     */
    @Transactional
    public void updateRootNetworkApplicability(@NonNull List<UUID> modificationUuids, @NonNull String rootNetworkTag, boolean applicable) {
        getApplicabilityHolders(getModificationEntitiesWithApplicabilities(modificationUuids))
            .forEach(holder -> holder.setApplicability(rootNetworkTag, applicable));
    }

    /**
     * @return for each of the given entities, itself or, when it is a reference, the modification carrying the applicabilities
     */
    private List<ModificationEntity> getApplicabilityHolders(List<ModificationEntity> entities) {
        List<UUID> referencedUuids = entities.stream()
            .filter(ModificationReferenceEntity.class::isInstance)
            .map(entity -> ((ModificationReferenceEntity) entity).getReferencedId())
            .distinct()
            .toList();
        if (referencedUuids.isEmpty()) {
            return entities;
        }
        Map<UUID, ModificationEntity> holdersByUuid = getModificationEntitiesWithApplicabilities(referencedUuids).stream()
            .collect(Collectors.toMap(ModificationEntity::getId, Function.identity()));
        return entities.stream()
            .map(entity -> entity instanceof ModificationReferenceEntity reference ? holdersByUuid.get(reference.getReferencedId()) : entity)
            .toList();
    }

    /**
     * Gives an applicability for {@code newTag} to the modifications of the given groups and to the shared ones they
     * point to, unless they already have one for it: they are applicable on it unless they are not applicable on
     * another tag, of the study or not.
     */
    @Transactional
    public void addRootNetworkTag(@NonNull List<UUID> groupUuids, @NonNull String newTag) {
        List<UUID> ownedUuids = getContainedModificationUuidsNonTransactional(groupUuids);
        if (ownedUuids.isEmpty()) {
            return;
        }
        Set<UUID> sharedModificationTreesUuids = getSharedModificationTrees(ownedUuids).allUuids();
        modificationRepository.findAllWithApplicabilitiesByIdIn(SetUtils.union(Set.copyOf(ownedUuids), sharedModificationTreesUuids)).stream()
                .filter(Predicate.not(ModificationReferenceEntity.class::isInstance))
                .forEach(modification -> modification.addApplicabilityIfMissing(newTag));
    }

    /**
     * Moves the applicability entries of {@code oldTag} to {@code newTag}, after dropping the entries of {@code newTag}:
     * <ul>
     *     <li>on an owned modification, the entry of the old tag is renamed;</li>
     *     <li>on a writable shared modification and its content, which may still be used elsewhere with the old tag, it
     *     is copied under the new tag.</li>
     * </ul>
     *
     * @param ownedUuids the owned modifications, the content of their composites included
     * @param writableSharedUuids the shared modifications, among the ones the owned modifications point to, the user can write on
     */
    @Transactional
    public void renameRootNetworkTag(@NonNull Collection<UUID> ownedUuids, @NonNull Collection<UUID> writableSharedUuids,
                                     @NonNull String oldTag, @NonNull String newTag) {
        if (ownedUuids.isEmpty()) {
            return;
        }
        Set<UUID> writableSharedAndChildrenUuids = SetUtils.union(Set.copyOf(writableSharedUuids), Set.copyOf(getContainedModificationUuidsNonTransactional(writableSharedUuids)));
        // owned UUIDs that are references does not contain applicability, so it will be ignored
        modificationRepository.deleteRootNetworkApplicabilities(SetUtils.union(Set.copyOf(ownedUuids), writableSharedAndChildrenUuids), List.of(newTag));
        if (!writableSharedAndChildrenUuids.isEmpty()) {
            modificationRepository.copyRootNetworkApplicability(writableSharedAndChildrenUuids, oldTag, newTag);
        }
        modificationRepository.renameRootNetworkApplicability(ownedUuids, oldTag, newTag);
    }

    /**
     * @return the referenced modifications the given containers point to, directly or through other referenced modifications
     */
    @Transactional(readOnly = true)
    public Set<UUID> getReferencedModificationUuids(@NonNull List<UUID> containerUuids) {
        return getSharedModificationTrees(getContainedModificationUuidsNonTransactional(containerUuids)).sharedUuids();
    }

    /**
     * @return the shared modifications the given modifications refer to, however deep
     */
    @Transactional(readOnly = true)
    public Set<UUID> getSharedModificationUuids(@NonNull List<UUID> modificationUuids) {
        return getSharedModificationTrees(modificationUuids).sharedUuids();
    }

    /**
     * @return the shared modifications among or referred to by the given parameters, however deep
     */
    @Transactional(readOnly = true)
    public Set<UUID> getSharedModificationUuids(@NonNull List<UUID> containerUuids, @NonNull List<UUID> modificationUuids,
                                                @NonNull List<UUID> sharedUuids) {
        List<UUID> modificationTreesUuids = ListUtils.union(modificationUuids,
                getContainedModificationUuidsNonTransactional(ListUtils.union(containerUuids, modificationUuids)));
        List<UUID> referencedUuids = modificationTreesUuids.isEmpty() ? List.of() : modificationRepository.findReferencedModificationIds(modificationTreesUuids);
        return getSharedModificationTreesFrom(ListUtils.union(sharedUuids, referencedUuids)).sharedUuids();
    }

    /**
     * @return the root network tags each given modification and its content holds an applicability for, sorted
     */
    @Transactional(readOnly = true)
    public List<String> getCommonRootNetworkTags(@NonNull Set<UUID> modificationUuids) {
        Set<UUID> modificationTreesUuids = SetUtils.union(modificationUuids, Set.copyOf(getContainedModificationUuidsNonTransactional(modificationUuids)));
        return modificationRepository.findAllWithApplicabilitiesByIdIn(modificationTreesUuids).stream()
                .filter(Predicate.not(ModificationReferenceEntity.class::isInstance))
                .map(ModificationEntity::getRootNetworkTags)
                .reduce(SetUtils::intersection)
                .map(tags -> tags.stream().sorted().toList())
                .orElse(List.of());
    }

    /**
     * Drops the applicability entries of {@code tags}:
     * <ul>
     *     <li>for every modification the given groups own, the content of their composites included;</li>
     *     <li>for the given modifications, and the content of those that are composites.</li>
     * </ul>
     * A shared modification they refer to is left alone: another group may still name a root network with one of those
     * tags.
     */
    @Transactional
    public void deleteRootNetworkTags(@NonNull List<UUID> groupUuids, @NonNull List<UUID> modificationUuids, @NonNull List<String> tags) {
        if (tags.isEmpty()) {
            return;
        }
        List<UUID> modificationTreesUuids = ListUtils.union(modificationUuids,
                getContainedModificationUuidsNonTransactional(ListUtils.union(groupUuids, modificationUuids)));
        if (!modificationTreesUuids.isEmpty()) {
            modificationRepository.deleteRootNetworkApplicabilities(modificationTreesUuids, tags);
        }
    }

    private void setDefaultApplicabilitiesIfMissing(List<ModificationEntity> modificationEntities, Collection<String> rootNetworkTags) {
        if (rootNetworkTags.isEmpty()) {
            return;
        }
        modificationEntities.forEach(entity -> setTreeDefaultApplicabilitiesIfMissing(entity, rootNetworkTags));
        List<UUID> sharedUuids = modificationEntities.stream()
                .flatMap(NetworkModificationRepository::referencesIn)
                .map(ModificationReferenceEntity::getReferencedId)
                .toList();
        if (sharedUuids.isEmpty()) {
            return;
        }
        modificationRepository.findAllWithApplicabilitiesByIdIn(getSharedModificationTreesFrom(sharedUuids).allUuids()).stream()
                .filter(Predicate.not(ModificationReferenceEntity.class::isInstance))
                .forEach(modification -> rootNetworkTags.forEach(modification::setDefaultApplicabilityIfMissing));
    }

    private static void retainTreeApplicabilities(ModificationEntity modificationEntity, Collection<String> rootNetworkTags) {
        if (rootNetworkTags.isEmpty() || modificationEntity instanceof ModificationReferenceEntity) {
            return;
        }
        modificationEntity.retainApplicabilities(rootNetworkTags);
        if (modificationEntity instanceof CompositeModificationEntity composite) {
            composite.getModifications().forEach(content -> retainTreeApplicabilities(content, rootNetworkTags));
        }
    }

    private static void setTreeDefaultApplicabilitiesIfMissing(ModificationEntity modificationEntity, Collection<String> rootNetworkTags) {
        if (rootNetworkTags.isEmpty() || modificationEntity instanceof ModificationReferenceEntity) {
            return;
        }
        rootNetworkTags.forEach(modificationEntity::setDefaultApplicabilityIfMissing);
        if (modificationEntity instanceof CompositeModificationEntity composite) {
            composite.getModifications().forEach(content -> setTreeDefaultApplicabilitiesIfMissing(content, rootNetworkTags));
        }
    }

    /**
     * @return the modifications the given containers hold, the content of their composites included. A given uuid which is
     * not a container's, such as a modification other than a composite, is simply ignored.
     */
    @Transactional(readOnly = true)
    public List<UUID> getContainedModificationUuids(@NonNull Collection<UUID> containerUuids) {
        return getContainedModificationUuidsNonTransactional(containerUuids);
    }

    private List<UUID> getContainedModificationUuidsNonTransactional(Collection<UUID> containerUuids) {
        return containerUuids.isEmpty() ? List.of() : modificationRepository.findAllDescendantModificationIdsByContainerIds(containerUuids);
    }

    /**
     * @return the shared modifications the references among {@code modificationUuids} point to, directly or through
     * other shared modifications, and all their children
     */
    private SharedModificationTrees getSharedModificationTrees(List<UUID> modificationUuids) {
        return getSharedModificationTreesFrom(modificationRepository.findReferencedModificationIds(modificationUuids));
    }

    private SharedModificationTrees getSharedModificationTreesFrom(Collection<UUID> sharedModificationUuids) {
        Set<UUID> sharedUuids = new LinkedHashSet<>();
        Set<UUID> childrenUuids = new LinkedHashSet<>();
        List<UUID> sharedUuidsToResolve = sharedModificationUuids.stream().distinct().toList();
        while (!sharedUuidsToResolve.isEmpty()) {
            sharedUuids.addAll(sharedUuidsToResolve);
            List<UUID> nestedUuids = getContainedModificationUuidsNonTransactional(sharedUuidsToResolve);
            childrenUuids.addAll(nestedUuids);
            sharedUuidsToResolve = nestedUuids.isEmpty() ? List.of() : modificationRepository.findReferencedModificationIds(nestedUuids).stream()
                    .filter(sharedUuid -> !sharedUuids.contains(sharedUuid))
                    .toList();
        }
        return new SharedModificationTrees(sharedUuids, childrenUuids);
    }

    @Transactional
    public void updateModification(@NonNull UUID modificationUuid, @NonNull ModificationInfos modificationInfos) {
        ModificationEntity entity = getModificationEntity(modificationUuid);
        // Tabular modifications optimization:
        // Before updating/adding with new sub-modifications, we delete and clear existing sub-modifications manually
        // to avoid JPA to make a huge query to find them (no need to read them, they are going to be replaced).
        if (modificationInfos.getType() == ModificationType.TABULAR_CREATION
                || modificationInfos.getType() == ModificationType.TABULAR_MODIFICATION
                || modificationInfos.getType() == ModificationType.LIMIT_SETS_TABULAR_MODIFICATION) {
            TabularModificationsEntity tabularEntity = (TabularModificationsEntity) entity;
            deleteTabularModificationSubModifications(tabularEntity);
            tabularEntity.update(modificationInfos);
        } else {
            entity.update(modificationInfos);
        }
    }

    /**
     * @return the modification references among the deleted modifications
     */
    @Transactional
    public List<ModificationReferenceData> deleteStashedModificationFromGroups(List<UUID> groupUuids) {
        return deleteModifications(getModificationGroups(groupUuids).stream()
                .flatMap(group -> group.removeAllStashedModifications().stream()).toList());
    }

    @Transactional(readOnly = true)
    public List<ModificationMetadata> getModificationsBaseInfos(List<UUID> uuids) {
        return modificationRepository.findBaseByIdIn(uuids).stream()
            .map(ModificationEntity::toModificationMetadata)
            .toList();
    }

    /**
     * WARNING : the given modifications must no longer be held by a loaded container that outlives the deletion: its PERSIST
     * cascade would cancel the deletion at flush time.
     * @return the modification references among the deleted modifications, the content of the composites included
     */
    private List<ModificationReferenceData> deleteModifications(@NonNull List<ModificationEntity> modificationEntities) {
        if (modificationEntities.isEmpty()) {
            return List.of();
        }
        // This optimizes the treatment for tabular modifications but reduces efficiency for a list of 'unitary'
        // modifications. Nevertheless, for the volumes we are considering (max few hundreds) it is still very
        // efficient so no need to dig deeper about that for now.

        List<ModificationEntity> modificationEntitiesToDelete = withCompositesContent(modificationEntities);

        // delete tabular modifications/creations
        List<TabularModificationsEntity> tabularModificationsToDelete = modificationEntitiesToDelete.stream().filter(TabularModificationsEntity.class::isInstance).map(
                TabularModificationsEntity.class::cast).toList();
        tabularModificationsToDelete.forEach(m -> m.setContainer(null));
        tabularModificationsToDelete.forEach(this::deleteTabularModification);

        List<UUID> uuidsToDelete = modificationEntitiesToDelete.stream()
                .filter(Predicate.not(TabularModificationsEntity.class::isInstance))
                .map(ModificationEntity::getId).toList();
        if (!uuidsToDelete.isEmpty()) {
            modificationApplicationInfosService.deleteAllByModificationIds(uuidsToDelete);
            modificationRepository.deleteAllByIdIn(uuidsToDelete);
            // bulk delete bypasses orphanRemoval; content shares the composite's id, so reap by the same ids.
            // (Or declare ON DELETE CASCADE composite_container.id -> modification_container.id and skip this.)
            List<UUID> compositeIds = modificationEntitiesToDelete.stream()
                    .filter(CompositeModificationEntity.class::isInstance)
                    .map(ModificationEntity::getId)
                    .toList();
            compositeContainerRepository.deleteAllById(compositeIds);
        }
        return toReferencesDataWithoutContainer(modificationEntitiesToDelete);
    }

    /**
     * Keeps only the modification references among the given modifications
     * @return their data with a null container
     */
    private static List<ModificationReferenceData> toReferencesDataWithoutContainer(List<ModificationEntity> modificationEntities) {
        return modificationEntities.stream()
                .filter(ModificationReferenceEntity.class::isInstance)
                .map(ModificationReferenceEntity.class::cast)
                .map(reference -> new ModificationReferenceData(reference.getId(), reference.getReferencedId(), null))
                .toList();
    }

    /**
     * @return the given modifications followed by the content of their composites at any depth
     */
    private List<ModificationEntity> withCompositesContent(List<ModificationEntity> modificationEntities) {
        List<UUID> compositeIds = modificationEntities.stream()
                .filter(CompositeModificationEntity.class::isInstance)
                .map(ModificationEntity::getId)
                .toList();
        if (compositeIds.isEmpty()) {
            return modificationEntities;
        }
        return Stream.concat(modificationEntities.stream(),
                modificationRepository.findAllById(modificationRepository.findAllDescendantModificationIdsByContainerIds(compositeIds)).stream()).distinct().toList();
    }

    private void deleteSomeLineTabularSubModifications(List<UUID> subModificationsIds) {
        List<UUID> opLimitsGroupsIds = modificationRepository.findLineModificationOpLimitsGroupsIdsByBranchIds(subModificationsIds);
        List<UUID> currentLimitsIds = modificationRepository.findCurrentLimitsIdsByOpLimitsGroupsIds(opLimitsGroupsIds);
        lineModificationRepository.deleteSomeTabularSubModifications(currentLimitsIds, opLimitsGroupsIds, subModificationsIds);
    }

    private void deleteSomeTwtTabularSubModifications(List<UUID> subModificationsIds) {
        List<UUID> opLimitsGroupsIds = modificationRepository.findTwtModificationOpLimitsGroupsIdsByBranchIds(subModificationsIds);
        List<UUID> currentLimitsIds = modificationRepository.findCurrentLimitsIdsByOpLimitsGroupsIds(opLimitsGroupsIds);
        twoWindingsTransformerModificationRepository.deleteSomeTabularSubModifications(currentLimitsIds, opLimitsGroupsIds, subModificationsIds);
    }

    private void deleteAllTabularSubModificationsUsingPartition(ModificationType tabularModificationType, List<UUID> subModificationsIds) {
        switch (tabularModificationType) {
            case GENERATOR_CREATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(generatorCreationRepository::deleteSomeTabularSubModifications);
            case LOAD_CREATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(loadCreationRepository::deleteSomeTabularSubModifications);
            case SHUNT_COMPENSATOR_CREATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(shuntCompensatorCreationRepository::deleteSomeTabularSubModifications);
            case BATTERY_CREATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(batteryCreationRepository::deleteSomeTabularSubModifications);
            case GENERATOR_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(generatorModificationRepository::deleteSomeTabularSubModifications);
            case LOAD_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(loadModificationRepository::deleteSomeTabularSubModifications);
            case SHUNT_COMPENSATOR_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(shuntCompensatorModificationRepository::deleteSomeTabularSubModifications);
            case BATTERY_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(batteryModificationRepository::deleteSomeTabularSubModifications);
            case VOLTAGE_LEVEL_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(voltageLevelModificationRepository::deleteSomeTabularSubModifications);
            case LINE_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_WITH_LIMITSET_DELETION_BATCH_SIZE).forEach(this::deleteSomeLineTabularSubModifications);
            case TWO_WINDINGS_TRANSFORMER_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_WITH_LIMITSET_DELETION_BATCH_SIZE).forEach(this::deleteSomeTwtTabularSubModifications);
            case SUBSTATION_MODIFICATION ->
                Lists.partition(subModificationsIds, SQL_SUB_MODIFICATION_DELETION_BATCH_SIZE).forEach(substationModificationRepository::deleteSomeTabularSubModifications);
            default ->
                throw new UnsupportedOperationException(String.format("No sub-modifications deletion method for type: %s", tabularModificationType));
        }
    }

    private void deleteTabularModification(TabularModificationsEntity tabularEntity) {
        UUID modificationUuid = tabularEntity.getId();
        List<UUID> modificationToCleanUuids = new ArrayList<>();
        modificationToCleanUuids.add(modificationUuid);
        List<UUID> subModificationsIds = modificationRepository.findSubModificationIdsByTabularModificationId(modificationUuid);
        modificationToCleanUuids.addAll(subModificationsIds);
        modificationApplicationInfosService.deleteAllByModificationIds(modificationToCleanUuids);
        tabularPropertyRepository.deleteTabularProperties(modificationUuid);
        deleteAllTabularSubModificationsUsingPartition(tabularEntity.getModificationType(), subModificationsIds);
        // line functions work for any type
        lineModificationRepository.deleteTabularModificationModifications(modificationUuid, subModificationsIds);
        lineModificationRepository.deleteTabularModificationItself(modificationUuid);
    }

    private void deleteTabularModificationSubModifications(TabularModificationsEntity tabularModificationEntity) {
        UUID modificationId = tabularModificationEntity.getId();
        List<UUID> subModificationsIds = modificationRepository.findSubModificationIdsByTabularModificationId(modificationId);
        tabularModificationEntity.setModifications(null);
        modificationApplicationInfosService.deleteAllByModificationIds(subModificationsIds);
        deleteAllTabularSubModificationsUsingPartition(tabularModificationEntity.getModificationType(), subModificationsIds);
        // line function works for any type
        lineModificationRepository.deleteTabularModificationModifications(modificationId, subModificationsIds);
    }

    @Transactional
    public List<ModificationInfos> saveDuplicateModifications(@NonNull UUID targetGroupUuid, UUID originGroupUuid, @NonNull List<UUID> modificationsUuids,
                                                              @NonNull Collection<String> rootNetworkTags) {
        List<ModificationInfos> modificationInfos = originGroupUuid != null
                ? getModificationsInfos(getModificationContainer(originGroupUuid), StashedFilter.UNSTASHED)
                : getModificationsInfosInGivenOrder(modificationsUuids);
        List<ModificationEntity> newEntities = saveModificationInfosNonTransactional(targetGroupUuid, modificationInfos, rootNetworkTags);
        // We can't return modificationInfos directly because it wouldn't have the IDs coming from the new saved entities
        return toModificationsInfosAlreadySaved(newEntities);
    }

    /**
     * Copies the unstashed modifications of the source group, applicabilities included, at the end of the target group.
     * Nothing is done, not even creating the target group, when the source group does not exist.
     */
    @Transactional
    public void duplicateUnstashedModifications(@NonNull UUID sourceGroupUuid, @NonNull UUID targetGroupUuid, @NonNull Collection<String> rootNetworkTags) {
        modificationContainerRepository.findById(sourceGroupUuid).ifPresent(sourceGroup ->
            saveModificationInfosNonTransactional(targetGroupUuid, getModificationsInfos(sourceGroup, StashedFilter.UNSTASHED), rootNetworkTags));
    }

    /**
     * Copies the unstashed modifications of each source group, applicabilities included, into its own new target group,
     * all or nothing: nothing is copied when a source group does not exist, when a target group (or any other container)
     * already exists or when a target group is given for several source groups.
     * A target group is created even when its source group holds no unstashed modification.
     */
    @Transactional
    public void duplicateGroups(@NonNull Map<UUID, UUID> targetGroupUuidBySourceGroupUuid, @NonNull Collection<String> rootNetworkTags) {
        assertDistinctTargetGroups(targetGroupUuidBySourceGroupUuid.values());

        Map<UUID, ModificationGroupEntity> sourceGroups = modificationGroupRepository.findAllById(targetGroupUuidBySourceGroupUuid.keySet()).stream()
                .collect(Collectors.toMap(ModificationGroupEntity::getId, Function.identity()));
        List<String> missingSourceGroups = targetGroupUuidBySourceGroupUuid.keySet().stream()
                .filter(sourceGroupUuid -> !sourceGroups.containsKey(sourceGroupUuid))
                .map(UUID::toString).toList();
        if (!missingSourceGroups.isEmpty()) {
            throw new NetworkModificationServerException(MODIFICATION_GROUPS_NOT_FOUND,
                String.format(MODIFICATION_GROUPS_NOT_FOUND.messageTemplate(), missingSourceGroups),
                Map.of("groupIds", String.join(", ", missingSourceGroups)));
        }

        List<String> existingTargetGroups = modificationContainerRepository.findAllById(targetGroupUuidBySourceGroupUuid.values()).stream()
                .map(container -> container.getId().toString()).toList();
        if (!existingTargetGroups.isEmpty()) {
            throw new NetworkModificationServerException(MODIFICATION_GROUPS_ALREADY_EXIST,
                String.format(MODIFICATION_GROUPS_ALREADY_EXIST.messageTemplate(), existingTargetGroups),
                Map.of("groupIds", String.join(", ", existingTargetGroups)));
        }

        targetGroupUuidBySourceGroupUuid.forEach((sourceGroupUuid, targetGroupUuid) -> saveModificationInfosNonTransactional(targetGroupUuid,
            getModificationsInfos(sourceGroups.get(sourceGroupUuid), StashedFilter.UNSTASHED), rootNetworkTags));
    }

    private static void assertDistinctTargetGroups(Collection<UUID> targetGroupUuids) {
        if (targetGroupUuids.stream().anyMatch(Objects::isNull)) {
            throw new NetworkModificationServerException(MODIFICATION_GROUPS_DUPLICATION_ARGUMENT_ERROR,
                String.format(MODIFICATION_GROUPS_DUPLICATION_ARGUMENT_ERROR.messageTemplate(), "a target group is missing"));
        }
        List<String> sharedTargetGroups = targetGroupUuids.stream()
                .collect(Collectors.groupingBy(Function.identity(), Collectors.counting()))
                .entrySet().stream()
                .filter(entry -> entry.getValue() > 1)
                .map(entry -> entry.getKey().toString()).toList();
        if (!sharedTargetGroups.isEmpty()) {
            throw new NetworkModificationServerException(MODIFICATION_GROUPS_DUPLICATION_ARGUMENT_ERROR,
                String.format(MODIFICATION_GROUPS_DUPLICATION_ARGUMENT_ERROR.messageTemplate(),
                    "target groups " + sharedTargetGroups + " are given for several source groups"),
                Map.of("groupIds", String.join(", ", sharedTargetGroups)));
        }
    }

    @Transactional
    public List<ModificationInfos> extractModificationsFromCompositesAndSave(@NonNull UUID targetGroupUuid, @NonNull List<UUID> compositesUuids,
                                                                             @NonNull Collection<String> rootNetworkTags) {
        List<ModificationInfos> modificationInfos = getCompositeModificationsInfos(compositesUuids);
        List<ModificationEntity> newEntities = saveModificationInfosNonTransactional(targetGroupUuid, modificationInfos, rootNetworkTags);
        // We can't return modificationInfos directly because it wouldn't have the IDs coming from the new saved entities
        return toModificationsInfosAlreadySaved(newEntities);
    }

    @Transactional
    public List<ModificationInfos> insertCompositeModifications(
            @NonNull UUID targetGroupUuid,
            @NonNull List<CompositeInfos> compositeInfos,
            @NonNull Collection<String> rootNetworkTags) {
        // preload the composite modifications to optimize queries
        List<ModificationInfos> sourceInfos = toModificationsInfosWithApplicabilities(compositeInfos.stream()
                .map(compositeToBeInserted -> getModificationEntity(compositeToBeInserted.id()))
                .toList());
        List<ModificationInfos> newCompositeModifications = new ArrayList<>();
        for (int i = 0; i < compositeInfos.size(); i++) {
            CompositeInfos compositeToBeInserted = compositeInfos.get(i);
            CompositeModificationInfos compositeModification = (CompositeModificationInfos) sourceInfos.get(i);
            if (compositeModification != null) {
                if (compositeToBeInserted.isShared()) {
                    // inserting a shared composite modification means that we create a new reference to it
                    ModificationReferenceInfos newModificationReference = ModificationReferenceInfos.builder()
                            .referencedId(compositeToBeInserted.id())
                            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                            .referencedInfos(compositeModification)
                            .description(compositeToBeInserted.description())
                            .build();
                    newCompositeModifications.add(newModificationReference);
                } else {
                    // apply the new composite name to the corresponding composite modification
                    compositeModification.setName(compositeToBeInserted.name());
                    compositeModification.setDescription(compositeToBeInserted.description());
                    newCompositeModifications.add(compositeModification);
                }
            } else {
                LOGGER.error("Could not find composite modification with uuid {} to apply its name {}", compositeToBeInserted.id(), compositeToBeInserted.name());
            }
        }
        List<ModificationEntity> newEntities = saveModificationInfosNonTransactional(targetGroupUuid, newCompositeModifications, rootNetworkTags);
        return toModificationsInfosAlreadySaved(newEntities);
    }

    /**
     * Takes a composite modification out of its container so that it can be stored as an element in the directory
     * server, and puts a reference to it at the very same place in that container. The composite modification keeps
     * the same uuid, only its container changes.
     * <p>
     * The composite may be nested in other composites : its own container is then the composite containing it, but the
     * group of the node still has to be reached by walking the containers up, so that only a composite belonging to
     * that group - and not one contained by an already shared composite - can be extracted.
     * @param groupUuid group the composite modification belongs to, possibly through other composites
     * @param modificationUuid uuid of the composite modification to share
     * @param name name given to the shared composite modification, null to keep the current one
     * @return the reference left in place of the composite modification
     */
    @Transactional
    public ModificationReferenceData shareCompositeModification(@NonNull UUID groupUuid, @NonNull UUID modificationUuid, String name, String description) {
        ModificationGroupEntity groupEntity = getModificationGroup(groupUuid);
        ModificationEntity modificationEntity = getModificationEntity(modificationUuid);
        if (!(modificationEntity instanceof CompositeModificationEntity compositeEntity)) {
            String expectedType = ModificationType.COMPOSITE_MODIFICATION.name();
            throw new NetworkModificationServerException(MODIFICATION_BAD_TYPE,
                String.format(MODIFICATION_BAD_TYPE.messageTemplate(), modificationUuid, modificationEntity.getType(), expectedType),
                Map.of(MODIFICATION_ID, modificationUuid.toString(), "modificationType", modificationEntity.getType(), "expectedModificationType", expectedType));
        }
        assertBelongsToGroup(compositeEntity, groupUuid);
        assertContainsNoSharedModification(compositeEntity);
        AbstractModificationContainerEntity containerEntity = compositeEntity.getContainer();

        ModificationReferenceInfos referenceInfos = ModificationReferenceInfos.builder()
            .referencedId(modificationUuid)
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedInfos(loadCompositeModificationMetadata(compositeEntity))
            .build();
        ModificationEntity referenceEntity = ModificationEntity.fromDTO(referenceInfos);

        // the reference takes the place - and the order - of the shared composite modification
        containerEntity.addModification(referenceEntity, compositeEntity.getModificationsOrder());
        containerEntity.removeModifications(List.of(modificationUuid));
        groupEntity.detachModifications(List.of(compositeEntity));
        compositeEntity.updateNameAndDescription(ModificationMetadata.builder().name(name).description(description).build());
        return new ModificationReferenceData(referenceEntity.getId(), modificationUuid,
            containerEntity.isComposite() ? containerEntity.getId() : null);
    }

    /**
     * Asserts the modification belongs to the given group, walking the containers up : a modification nested in
     * composites of the group belongs to it, one contained by an already shared composite does not.
     */
    private void assertBelongsToGroup(ModificationEntity modificationEntity, UUID groupUuid) {
        AbstractModificationContainerEntity containerEntity = modificationEntity.getContainer();
        while (containerEntity != null && containerEntity.isComposite()) {
            containerEntity = getModificationEntity(containerEntity.getId()).getContainer();
        }
        // a null container means a shared composite has been reached : sharing takes a composite out of its group
        if (containerEntity == null || !groupUuid.equals(containerEntity.getId())) {
            throw new NetworkModificationServerException(MODIFICATION_NOT_FOUND,
                String.format("Modification %s is not owned by group %s", modificationEntity.getId(), groupUuid),
                Map.of(MODIFICATION_ID, modificationEntity.getId(), "groupId", groupUuid));
        }
    }

    private void assertContainsNoSharedModification(CompositeModificationEntity compositeEntity) {
        if (modificationRepository.existsReferenceInContainersSubtrees(List.of(compositeEntity.getId()))) {
            throw new NetworkModificationServerException(MODIFICATION_CONTAINS_SHARED,
                String.format(MODIFICATION_CONTAINS_SHARED.messageTemplate(), compositeEntity.getId()),
                Map.of(MODIFICATION_ID, compositeEntity.getId()));
        }
    }

    private AbstractModificationContainerEntity getContainer(ModificationContainerInfos containerInfos) {
        UUID containerId = resolveContainerId(containerInfos);
        AbstractModificationContainerEntity containerEntity = modificationContainerRepository.findById(containerId).orElseGet(() -> {
            if (ModificationContainerType.GROUP.equals(containerInfos.type())) {
                return modificationGroupRepository.save(new ModificationGroupEntity(containerId));
            } else {
                throw getModificationContainerNotFoundException(containerInfos.id(), containerInfos.type());
            }
        });
        if (!containerInfos.type().name().equals(containerEntity.getType())) {
            throw new NetworkModificationServerException(MODIFICATION_CONTAINER_BAD_TYPE,
                String.format(MODIFICATION_CONTAINER_BAD_TYPE.messageTemplate(), containerInfos.id(), containerEntity.getType(), containerInfos.type().name()),
                Map.of(CONTAINER_ID, containerInfos.id(), "containerType", containerEntity.getType(), "expectedContainerType", containerInfos.type().name()));
        }
        return containerEntity;
    }

    /**
     * A COMPOSITE container may be designated through a modification reference, in the ModificationContainerInfos dto:
     * in that case the actual container is the shared composite the reference points to.
     */
    private UUID resolveContainerId(ModificationContainerInfos containerInfos) {
        if (ModificationContainerType.COMPOSITE.equals(containerInfos.type())) {
            return modificationRepository.findById(containerInfos.id())
                    .filter(ModificationReferenceEntity.class::isInstance)
                    .map(entity -> ((ModificationReferenceEntity) entity).getReferencedId())
                    .orElse(containerInfos.id());
        }
        return containerInfos.id();
    }

    public ModificationContainerType getContainerType(ModificationEntity m) {
        ModificationContainerType containerType = modificationContainerRepository.getTypeById(m.getContainerUuid());
        if (containerType == null) {
            throw new NetworkModificationServerException(MODIFICATION_CONTAINER_TYPE_NOT_FOUND,
                String.format(MODIFICATION_CONTAINER_TYPE_NOT_FOUND.messageTemplate(), m.getId()),
                Map.of(CONTAINER_ID, m.getId()));
        }
        return containerType;
    }

    @Transactional
    public UUID createCompositeModificationByAssembling(List<UUID> assembledModificationsUuids) {
        final UUID firstModifUuid = assembledModificationsUuids.getFirst();
        final ModificationEntity firstModificationEntity = getModificationEntity(firstModifUuid);
        final int targetIndex = firstModificationEntity.getModificationsOrder();
        ModificationGroupEntity targetGroup = null;
        CompositeContainerEntity targetComposite = null;
        if (getContainerType(firstModificationEntity) == ModificationContainerType.GROUP) {
            targetGroup = modificationGroupRepository.findById(firstModificationEntity.getContainerUuid()).orElse(null);
        } else {
            targetComposite = compositeContainerRepository.findById(firstModificationEntity.getContainerUuid()).orElse(null);
        }

        List<ModificationEntity> assembledModifications = assembledModificationsUuids.stream()
                .map(modificationRepository::findById).filter(Optional::isPresent).map(Optional::get).toList();

        // 1. clean the origin group, if any
        UUID originContainerId = assembledModifications.stream()
                .filter(mod -> getContainerType(mod) == ModificationContainerType.GROUP)
                .map(ModificationEntity::getContainerUuid).findFirst().orElse(null);
        ModificationGroupEntity originGroup = originContainerId != null
                ? modificationGroupRepository.findById(originContainerId).orElse(null) : null;
        if (originGroup != null) {
            List<ModificationEntity> kept = new ArrayList<>(originGroup.getModifications());
            kept.removeIf(mod -> assembledModificationsUuids.contains(mod.getId()));
            originGroup.setModifications(kept);
        }

        // 2. clean composites whose sub-modifications are assembled away
        for (ModificationEntity assembled : assembledModifications.stream()
                .filter(mod -> getContainerType(mod) == ModificationContainerType.COMPOSITE).toList()) {
            CompositeContainerEntity previousOwner = compositeContainerRepository.findById(assembled.getContainerUuid()).orElse(null);
            if (previousOwner != null) {
                List<ModificationEntity> left = new ArrayList<>(previousOwner.getModifications());
                left.removeIf(mod -> assembledModificationsUuids.contains(mod.getId()));
                previousOwner.setModifications(left);
            }
        }

        CompositeModificationInfos newCompositeInfos = CompositeModificationInfos.builder()
                .modificationsInfos(List.of())
                .name("Composite modification")
                .build();
        CompositeModificationEntity newLeaf = (CompositeModificationEntity) ModificationEntity.fromDTO(newCompositeInfos);
        getApplicabilityHolders(assembledModifications).stream()
                .flatMap(holder -> holder.getRootNetworkTags().stream())
                .distinct()
                .forEach(newLeaf::setDefaultApplicabilityIfMissing);
        newLeaf.setModifications(assembledModifications);

        if (targetGroup != null) {
            List<ModificationEntity> mods = targetGroup.getNonStashedModifications();
            mods.add(targetIndex, newLeaf);
            targetGroup.setModifications(mods);
        } else if (targetComposite != null) {
            List<ModificationEntity> mods = new ArrayList<>(targetComposite.getModifications());
            mods.add(targetIndex, newLeaf);
            targetComposite.setModifications(mods);
        }
        return modificationRepository.save(newLeaf).getId();
    }
}
