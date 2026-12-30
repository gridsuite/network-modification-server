/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import com.powsybl.ws.commons.security.restclient.RestClientAuthorizationService;
import lombok.NonNull;
import org.gridsuite.modification.server.dto.ModificationMoveInfos;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.gridsuite.modification.server.repositories.ModificationRepository;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.stereotype.Service;
import org.springframework.web.client.HttpClientErrorException;

import java.util.*;
import java.util.stream.Stream;

import static org.gridsuite.modification.server.error.ModificationBusinessErrorCode.MODIFICATIONS_CONTAINS_WRITE_FORBIDDEN_SHARED;
import static org.gridsuite.modification.server.error.ModificationBusinessErrorCode.SHARED_MODIFICATION_ACTIVATION_FORBIDDEN;

/**
 * Authorization checks used in the {@code @PreAuthorize} of the endpoints.
 * <p>
 * The modifications are not elements of the directory-server, only the shared ones are: the given modifications are
 * first resolved into the shared modifications they impact, the permissions then being checked on these through the
 * {@link RestClientAuthorizationService} of powsybl-ws-commons. The directory-server is not called when none is impacted.
 *
 * @author Florent MILLOT <florent.millot at rte-france.com>
 */
@Service
// same conditions as the RestClientAuthorizationService of powsybl-ws-commons this service relies on
@ConditionalOnWebApplication(type = ConditionalOnWebApplication.Type.SERVLET)
@ConditionalOnProperty(prefix = "powsybl-ws.autoconfigure", name = "authorization-system.enable")
public class ModificationAuthorizationService {

    private final RestClientAuthorizationService authorizationService;

    private final ModificationRepository modificationRepository;

    public ModificationAuthorizationService(RestClientAuthorizationService authorizationService,
                                            ModificationRepository modificationRepository) {
        this.authorizationService = authorizationService;
        this.modificationRepository = modificationRepository;
    }

    /**
     * Whether the user can read the shared modifications the given modification belongs or refers to.
     */
    public boolean canReadModifications(@NonNull UUID modificationUuid) {
        Set<UUID> sharedUuids = findSharedUuids(List.of(modificationUuid));
        return sharedUuids.isEmpty() || authorizationService.canRead(List.copyOf(sharedUuids));
    }

    public boolean canWriteModifications(@NonNull UUID modificationUuid) {
        return canWriteModifications(List.of(modificationUuid));
    }

    /**
     * Whether the user can write on the shared modifications impacted by an edition of the given modifications: the
     * shared ones among them, the shared composites they are nested in, and the shared modifications they refer to.
     */
    public boolean canWriteModifications(@NonNull Collection<UUID> modificationUuids) {
        if (modificationUuids.isEmpty()) {
            return true;
        }
        Set<UUID> sharedUuids = findSharedUuids(modificationUuids);
        if (sharedUuids.isEmpty()) {
            return true;
        }
        try {
            return authorizationService.canWrite(List.copyOf(sharedUuids));
        } catch (HttpClientErrorException.Forbidden _) {
            throw new NetworkModificationServerException(MODIFICATIONS_CONTAINS_WRITE_FORBIDDEN_SHARED);
        }
    }

    /**
     * Whether the user can write on the composites holding the given modifications, see {@link #canWriteModifications(Collection)}.
     * The modifications sitting directly under a group are not checked.
     */
    public boolean canWriteParentComposites(@NonNull Collection<UUID> modificationUuids) {
        return canWriteModifications(getParentCompositeUuids(modificationUuids).toList());
    }

    /**
     * Whether the user can change the activation of the given modifications, see {@link #canWriteParentComposites(Collection)}.
     * The activation is held by the references: the one of a shared modification can't be changed, whatever the permissions.
     */
    public boolean canUpdateActivation(@NonNull Collection<UUID> modificationUuids) {
        List<UUID> sharedUuids = modificationRepository.findReferencedIdsIn(modificationUuids);
        if (!sharedUuids.isEmpty()) {
            throw new NetworkModificationServerException(SHARED_MODIFICATION_ACTIVATION_FORBIDDEN,
                    String.format(SHARED_MODIFICATION_ACTIVATION_FORBIDDEN.messageTemplate(), sharedUuids));
        }
        return canWriteParentComposites(modificationUuids);
    }

    /**
     * Whether the user can write on the composites the modifications leave and the ones they enter,
     * see {@link #canWriteModifications(Collection)}.
     */
    public boolean canMoveModifications(@NonNull List<ModificationMoveInfos> moveInfos) {
        Stream<UUID> sourceComposites = getParentCompositeUuids(moveInfos.stream().map(ModificationMoveInfos::modificationUuid).toList());
        Stream<UUID> targetComposites = moveInfos.stream().map(ModificationMoveInfos::targetCompositeUuid).filter(Objects::nonNull);
        return canWriteModifications(Stream.concat(sourceComposites, targetComposites).distinct().toList());
    }

    private Set<UUID> findSharedUuids(Collection<UUID> modificationUuids) {
        Set<UUID> sharedUuids = new LinkedHashSet<>(modificationRepository.findAllReferencedModificationAncestorsUuids(modificationUuids));
        sharedUuids.addAll(modificationRepository.findReferencedIdsIn(modificationUuids));
        sharedUuids.addAll(modificationRepository.findReferencedModificationIds(modificationUuids));
        // the shared modifications that no node references yet
        sharedUuids.addAll(modificationRepository.findRootModificationIdsWithoutContainer(modificationUuids));
        return sharedUuids;
    }

    private Stream<UUID> getParentCompositeUuids(Collection<UUID> modificationUuids) {
        if (modificationUuids.isEmpty()) {
            return Stream.empty();
        }
        return modificationRepository.findCompositeContainersByModificationIdIn(modificationUuids).stream()
                .map(container -> UUID.fromString(container.getContainerId()));
    }
}
