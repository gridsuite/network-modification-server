/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import com.powsybl.ws.commons.security.restclient.RestClientAuthorizationService;
import org.gridsuite.modification.dto.CompositeModificationInfos;
import org.gridsuite.modification.dto.LoadModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.ModificationReferenceInfos;
import org.gridsuite.modification.server.ContextConfigurationWithTestChannel;
import org.gridsuite.modification.server.dto.ModificationMoveInfos;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.error.ModificationBusinessErrorCode;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.gridsuite.modification.server.repositories.NetworkModificationRepository;
import org.gridsuite.modification.server.utils.elasticsearch.DisableElasticsearch;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.web.client.HttpClientErrorException;

import java.util.List;
import java.util.Set;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.*;

/**
 * @author Florent MILLOT <florent.millot at rte-france.com>
 */
@SpringBootTest
@ContextConfigurationWithTestChannel
@DisableElasticsearch
class ModificationAuthorizationServiceTest {

    @Autowired
    private ModificationAuthorizationService modificationAuthorizationService;

    @Autowired
    private NetworkModificationRepository networkModificationRepository;

    @MockitoBean
    private RestClientAuthorizationService authorizationService;

    @Test
    void shouldNotCallDirectoryServerWithoutImpactedSharedModification() {
        UUID modificationUuid = saveModification(UUID.randomUUID(), dummyModification());
        UUID referenceUuid = saveModification(UUID.randomUUID(), elementaryReferenceTo(saveModification(UUID.randomUUID(), dummyModification())));

        assertTrue(modificationAuthorizationService.canWriteModifications(modificationUuid));
        assertTrue(modificationAuthorizationService.canWriteParentComposites(List.of(modificationUuid)));
        // activating or stashing a reference leaves the modification it points to untouched
        assertTrue(modificationAuthorizationService.canWriteParentComposites(List.of(referenceUuid)));
        assertTrue(modificationAuthorizationService.canUpdateActivation(List.of(modificationUuid, referenceUuid)));
        assertTrue(modificationAuthorizationService.canMoveModifications(List.of(new ModificationMoveInfos(modificationUuid, null, null))));
        assertTrue(modificationAuthorizationService.canWriteModifications(List.of()));

        verifyNoInteractions(authorizationService);
    }

    @Test
    void shouldCheckReferencedModification() {
        UUID sharedUuid = saveModification(UUID.randomUUID(), dummyModification());
        UUID referenceUuid = saveModification(UUID.randomUUID(), elementaryReferenceTo(sharedUuid));
        when(authorizationService.canWrite(List.of(sharedUuid))).thenReturn(true);

        assertTrue(modificationAuthorizationService.canWriteModifications(sharedUuid));
        // editing a reference edits the modification it points to
        assertTrue(modificationAuthorizationService.canWriteModifications(referenceUuid));

        verify(authorizationService, times(2)).canWrite(List.of(sharedUuid));

        // the activation of a shared modification can't be changed, even with the write permission on it
        List<UUID> activationUuids = List.of(referenceUuid, sharedUuid);
        NetworkModificationServerException exception = assertThrows(NetworkModificationServerException.class,
                () -> modificationAuthorizationService.canUpdateActivation(activationUuids));
        assertEquals(ModificationBusinessErrorCode.SHARED_MODIFICATION_ACTIVATION_FORBIDDEN, exception.getBusinessErrorCode());
        assertTrue(exception.getMessage().contains(sharedUuid.toString()));
    }

    @Test
    void shouldCheckReferencedAncestorsOfNestedModification() {
        assertTrue(modificationAuthorizationService.canWriteModifications(saveChildOfWritableSharedComposite()));
    }

    @Test
    void shouldCheckSharedParentCompositeOfNestedModification() {
        assertTrue(modificationAuthorizationService.canWriteParentComposites(List.of(saveChildOfWritableSharedComposite())));
        assertTrue(modificationAuthorizationService.canUpdateActivation(List.of(saveChildOfWritableSharedComposite())));
    }

    @Test
    void shouldCheckSourceAndTargetCompositesOfMovedModifications() {
        CompositeModificationInfos sourceComposite = saveSharedComposite(List.of(dummyModification()));
        UUID modificationUuid = sourceComposite.getModificationsInfos().getFirst().getUuid();
        UUID targetCompositeUuid = saveSharedComposite(List.of()).getUuid();
        // the order of the checked uuids does not matter
        when(authorizationService.canWrite(argThat((List<UUID> uuids) -> uuids.size() == 2
                && Set.copyOf(uuids).equals(Set.of(sourceComposite.getUuid(), targetCompositeUuid))))).thenReturn(true);

        // the source composite is read from the database, not from the request
        assertTrue(modificationAuthorizationService.canMoveModifications(List.of(new ModificationMoveInfos(modificationUuid, targetCompositeUuid, null))));
    }

    @Test
    void shouldThrowWhenWriteIsForbiddenOnSharedModification() {
        UUID sharedUuid = saveModification(UUID.randomUUID(), dummyModification());
        saveModification(UUID.randomUUID(), elementaryReferenceTo(sharedUuid));
        doThrow(HttpClientErrorException.create(HttpStatus.FORBIDDEN, "Forbidden", HttpHeaders.EMPTY, new byte[0], null))
                .when(authorizationService).canWrite(anyList());

        NetworkModificationServerException exception = assertThrows(NetworkModificationServerException.class,
                () -> modificationAuthorizationService.canWriteModifications(sharedUuid));
        assertEquals(ModificationBusinessErrorCode.MODIFICATIONS_CONTAINS_WRITE_FORBIDDEN_SHARED, exception.getBusinessErrorCode());
    }

    private UUID saveModification(UUID groupUuid, ModificationInfos modificationInfos) {
        return networkModificationRepository.saveModifications(groupUuid, List.of(ModificationEntity.fromDTO(modificationInfos))).getFirst().getUuid();
    }

    private UUID saveChildOfWritableSharedComposite() {
        CompositeModificationInfos sharedComposite = saveSharedComposite(List.of(dummyModification()));
        when(authorizationService.canWrite(List.of(sharedComposite.getUuid()))).thenReturn(true);
        return sharedComposite.getModificationsInfos().getFirst().getUuid();
    }

    private CompositeModificationInfos saveSharedComposite(List<ModificationInfos> children) {
        CompositeModificationInfos composite = (CompositeModificationInfos) networkModificationRepository.saveModifications(UUID.randomUUID(),
                List.of(ModificationEntity.fromDTO(compositeModification(children)))).getFirst();
        saveModification(UUID.randomUUID(), compositeReferenceTo(composite.getUuid()));
        return composite;
    }

    private static ModificationReferenceInfos elementaryReferenceTo(UUID sharedModificationUuid) {
        return ModificationReferenceInfos.builder()
                .referencedId(sharedModificationUuid)
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedInfos(dummyModification())
                .build();
    }

    private static ModificationReferenceInfos compositeReferenceTo(UUID sharedCompositeUuid) {
        return ModificationReferenceInfos.builder()
                .referencedId(sharedCompositeUuid)
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .referencedInfos(CompositeModificationInfos.builder().uuid(sharedCompositeUuid).build())
                .build();
    }

    private static LoadModificationInfos dummyModification() {
        return LoadModificationInfos.builder()
                .uuid(UUID.randomUUID())
                .equipmentId("dummyEquipmentId")
                .build();
    }

    private static CompositeModificationInfos compositeModification(List<ModificationInfos> children) {
        return CompositeModificationInfos.builder()
                .uuid(UUID.randomUUID())
                .modificationsInfos(children)
                .build();
    }
}
