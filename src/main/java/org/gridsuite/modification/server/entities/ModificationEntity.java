/*
  Copyright (c) 2021, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.entities;

import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.persistence.*;
import lombok.Getter;
import lombok.NoArgsConstructor;
import lombok.Setter;
import lombok.SneakyThrows;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.EquipmentAttributeModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.server.dto.ModificationMetadata;
import org.gridsuite.modification.server.entities.equipment.modification.attribute.EquipmentAttributeModificationEntity;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.hibernate.annotations.OnDelete;
import org.hibernate.annotations.OnDeleteAction;

import java.lang.reflect.Constructor;
import java.time.Instant;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Collectors;

import static org.gridsuite.modification.server.error.ModificationBusinessErrorCode.MODIFICATION_DESCRIPTION_MISSING;

/**
 * @author Slimane Amar <slimane.amar at rte-france.com>
 */
@NoArgsConstructor
@Getter
@Setter
@Entity
@SqlResultSetMapping(
        // for ModificationRepository findAllChildrenMetadata, need to specify for "date" otherwise depending on the driver and the database column type
        // (e.g. H2 with timestamptz column) hibernate does getObject(OffsetDateTime.class) and returns that and then spring data throws with
        // ->  UnsupportedOperation Cannot project java.time.OffsetDateTime to java.time.Instant; Target type is not an interface and no matching Converter found
        // Using Object.class for others for simplicity because they work without mapping and because we need to specify them all otherwise empirically we get null
        name = "ChildModificationMetadataMapping",
        columns = {
            @ColumnResult(name = "containerId", type = Object.class), // could be uuid and converted by hibernate directly instead of cast
            @ColumnResult(name = "id", type = Object.class), // could be uuid and converted by hibernate directly instead of cast
            @ColumnResult(name = "name", type = Object.class),
            @ColumnResult(name = "type", type = Object.class),
            @ColumnResult(name = "date", type = Instant.class),
            @ColumnResult(name = "stashed", type = Object.class),
            @ColumnResult(name = "activated", type = Object.class),
            @ColumnResult(name = "messageType", type = Object.class),
            @ColumnResult(name = "messageValues", type = Object.class),
            @ColumnResult(name = "description", type = Object.class)
        }
)
@Inheritance(strategy = InheritanceType.JOINED)
@Table(
        name = "modification",
        indexes = { @Index(name = "modification_container_idx", columnList = "container_id") }
)
public class ModificationEntity extends AbstractManuallyAssignedIdentifierEntity<UUID> {

    public static final int ROOT_NETWORK_TAG_MAX_LENGTH = 4;

    @Id
    @Column(name = "id")
    private UUID id;

    @Column(name = "name")
    private String name;

    @Column(name = "type")
    private String type;

    @Column(name = "date", columnDefinition = "timestamptz")
    private Instant date;

    @Column(name = "stashed", columnDefinition = "boolean default false")
    private Boolean stashed = false;

    // manages the order inside a group of modification in gridstudy AND for the order inside a composite modification
    @Column(name = "modifications_order")
    private int modificationsOrder;

    @Column(name = "message_type")
    private String messageType;

    @Column(name = "message_values")
    private String messageValues;

    @Column(name = "activated", columnDefinition = "boolean default true")
    private Boolean activated = true;

    @Column(name = "description", columnDefinition = "CLOB")
    private String description;

    // Applicability per root network tag: a tag without an entry is applicable.
    // Deletion is left to the database: cascading it here would make hibernate load the applicabilities of every
    // modification just to delete them. An entry is never removed from this list either, dropping one is only done
    // manually in SQL: see deleteRootNetworkApplicabilities.
    @OnDelete(action = OnDeleteAction.CASCADE)
    @OneToMany(mappedBy = "modification", cascade = {CascadeType.PERSIST, CascadeType.MERGE})
    private List<ModificationRootNetworkApplicabilityEntity> applicabilities = new ArrayList<>();

    @ManyToOne(fetch = FetchType.LAZY)
    @JoinColumn(name = "container_id", foreignKey = @ForeignKey(name = "modification_container_fk"))
    private AbstractModificationContainerEntity container;

    public ModificationEntity(UUID id, String name, String type, Instant date, Boolean stashed, Boolean activated, String messageType, String messageValues, String description) {
        this.id = id;
        this.name = name;
        this.type = type;
        this.date = date;
        this.stashed = stashed;
        this.activated = activated;
        this.messageType = messageType;
        this.messageValues = messageValues;
        this.description = description;
    }

    public ModificationEntity(UUID id, String name, String description, String type) {
        this.id = id;
        this.name = name;
        this.description = description;
        this.type = type;
    }

    protected ModificationEntity(ModificationInfos modificationInfos) {
        if (modificationInfos == null) {
            throw new NetworkModificationServerException(MODIFICATION_DESCRIPTION_MISSING);
        }
        // Always mint a fresh id here. We deliberately ignore modificationInfos.getUuid(): fromDTO is also
        // used to clone/duplicate existing modifications, and reusing the source uuid would collide. This
        // preserves the previous @GeneratedValue behaviour (a new id on every fromDTO). isNew stays true.
        this.id = UUID.randomUUID();
        //We need to limit the precision to avoid database precision storage limit issue (postgres has a precision of 6 digits while h2 can go to 9)
        this.date = Instant.now().truncatedTo(ChronoUnit.MICROS);
        // Do not put this stashed status in assignAttributes, it's not part of a network modification as such.
        this.stashed = modificationInfos.getStashed();
        // Preserve the default activation flag when missing
        if (modificationInfos.getActivated() != null) {
            this.activated = modificationInfos.getActivated();
        }
        if (modificationInfos.getApplicabilityByRootNetworkTag() != null) {
            modificationInfos.getApplicabilityByRootNetworkTag().forEach(this::setApplicability);
        }

        assignAttributes(modificationInfos);
    }

    public ModificationInfos toModificationInfos() {
        ModificationInfos modificationInfos = ModificationInfos.builder()
            .uuid(this.id)
            .name(this.name)
            .date(this.date)
            .stashed(this.stashed)
            .activated(this.activated)
            .description(this.description)
            .messageType(this.messageType)
            .messageValues(this.messageValues)
            .build();
        modificationInfos.setType(ModificationType.valueOf(this.type));
        return modificationInfos;
    }

    public ModificationMetadata toModificationMetadata() {
        return ModificationMetadata.builder()
            .id(this.id)
            .name(this.name)
            .description(this.description)
            .type(ModificationType.valueOf(this.type))
            .build();
    }

    public boolean isComposite() {
        return type.equals(ModificationType.COMPOSITE_MODIFICATION.name());
    }

    public boolean isReference() {
        return type.equals(ModificationType.MODIFICATION_REFERENCE.name());
    }

    public void update(ModificationInfos modificationInfos) {
        // Basic attributes are immutable in the database
        if (modificationInfos == null) {
            throw new NullPointerException("Impossible to update entity from null DTO");
        }
        assignAttributes(modificationInfos);
    }

    public void updateNameAndDescription(ModificationMetadata modificationMetadata) {
        if (modificationMetadata.getName() != null) {
            this.setName(modificationMetadata.getName());
        }
        if (modificationMetadata.getDescription() != null) {
            this.setDescription(modificationMetadata.getDescription());
        }
    }

    @SneakyThrows
    private void assignAttributes(ModificationInfos modificationInfos) {
        if (modificationInfos.getName() != null) {
            this.setName(modificationInfos.getName());
        }
        this.setType(modificationInfos.getType().name());
        this.setMessageType(modificationInfos.getType().name());
        if (modificationInfos.getDescription() != null) {
            this.setDescription(modificationInfos.getDescription());
        }
        this.setMessageValues(new ObjectMapper().writeValueAsString(modificationInfos.getMapMessageValues()));
    }

    public UUID getContainerUuid() {
        return container == null ? null : container.getId();
    }

    public void setApplicability(String rootNetworkTag, Boolean applicable) {
        findApplicability(rootNetworkTag).ifPresentOrElse(
            applicability -> applicability.setApplicable(applicable),
            () -> applicabilities.add(new ModificationRootNetworkApplicabilityEntity(this, rootNetworkTag, applicable)));
    }

    public void setDefaultApplicabilityIfMissing(String rootNetworkTag) {
        if (findApplicability(rootNetworkTag).isEmpty()) {
            applicabilities.add(new ModificationRootNetworkApplicabilityEntity(this, rootNetworkTag, true));
        }
    }

    public void addApplicabilityIfMissing(String rootNetworkTag) {
        if (findApplicability(rootNetworkTag).isEmpty()) {
            boolean applicable = applicabilities.stream().noneMatch(applicability -> Boolean.FALSE.equals(applicability.getApplicable()));
            applicabilities.add(new ModificationRootNetworkApplicabilityEntity(this, rootNetworkTag, applicable));
        }
    }

    public void retainApplicabilities(Collection<String> rootNetworkTags) {
        applicabilities.removeIf(applicability -> !rootNetworkTags.contains(applicability.getRootNetworkTag()));
    }

    public Set<String> getRootNetworkTags() {
        return applicabilities.stream().map(ModificationRootNetworkApplicabilityEntity::getRootNetworkTag).collect(Collectors.toSet());
    }

    private Optional<ModificationRootNetworkApplicabilityEntity> findApplicability(String rootNetworkTag) {
        return applicabilities.stream()
            .filter(applicability -> applicability.getRootNetworkTag().equals(rootNetworkTag))
            .findFirst();
    }

    public static ModificationEntity fromDTO(ModificationInfos dto) {
        if (dto instanceof EquipmentAttributeModificationInfos infos) {
            return EquipmentAttributeModificationEntity.createAttributeEntity(infos);
        }

        Class<? extends ModificationEntity> entityClass = EntityRegistry.getEntityClass(dto.getClass());
        if (entityClass != null) {
            try {
                Constructor<? extends ModificationEntity> constructor = entityClass.getConstructor(dto.getClass());
                return constructor.newInstance(dto);
            } catch (Exception e) {
                if (e.getCause() instanceof NetworkModificationServerException networkModificationServerException) {
                    throw networkModificationServerException;
                }
                throw new RuntimeException("Failed to map DTO to Entity", e);
            }
        } else {
            throw new IllegalArgumentException("No entity class registered for DTO class: " + dto.getClass());
        }
    }
}
