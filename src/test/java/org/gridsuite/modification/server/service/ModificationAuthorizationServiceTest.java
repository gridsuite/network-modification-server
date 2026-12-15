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
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.web.client.HttpClientErrorException;

import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.anyList;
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

    @BeforeEach
    void setUp() {
        when(authorizationService.canWrite(anyList())).thenReturn(true);
    }

    @Test
    void shouldNotCallDirectoryServerWithoutImpactedSharedModification() {
        UUID modificationUuid = saveModification(UUID.randomUUID(), dummyModification());

        assertTrue(modificationAuthorizationService.canWriteModifications(modificationUuid));
        assertTrue(modificationAuthorizationService.canWriteParentComposites(List.of(modificationUuid)), "a modification directly under a group has no parent composite");
        assertTrue(modificationAuthorizationService.canMoveModifications(List.of(new ModificationMoveInfos(modificationUuid, null, null, null))));
        assertTrue(modificationAuthorizationService.canWriteModifications(List.of()));

        verifyNoInteractions(authorizationService);
    }

    @Test
    void shouldCheckReferencedModification() {
        UUID sharedUuid = saveModification(UUID.randomUUID(), dummyModification());
        UUID referenceUuid = saveModification(UUID.randomUUID(), elementaryReferenceTo(sharedUuid));

        assertTrue(modificationAuthorizationService.canWriteModifications(sharedUuid));
        // editing a reference edits the modification it points to
        assertTrue(modificationAuthorizationService.canWriteModifications(referenceUuid));

        verify(authorizationService, times(2)).canWrite(List.of(sharedUuid));
    }

    @Test
    void shouldCheckReferencedAncestorsOfNestedModification() {
        CompositeModificationInfos sharedComposite = saveComposite(List.of(dummyModification()));
        UUID childUuid = sharedComposite.getModificationsInfos().getFirst().getUuid();
        saveModification(UUID.randomUUID(), compositeReferenceTo(sharedComposite.getUuid()));

        assertTrue(modificationAuthorizationService.canWriteModifications(childUuid));
        // the parent composites of the child are the shared composite itself
        assertTrue(modificationAuthorizationService.canWriteParentComposites(List.of(childUuid)));

        verify(authorizationService, times(2)).canWrite(List.of(sharedComposite.getUuid()));
    }

    @Test
    void shouldCheckTargetCompositeOfMovedModifications() {
        UUID groupUuid = UUID.randomUUID();
        UUID modificationUuid = saveModification(groupUuid, dummyModification());
        UUID targetCompositeUuid = saveModification(groupUuid, compositeModification(List.of()));
        saveModification(UUID.randomUUID(), compositeReferenceTo(targetCompositeUuid));

        assertTrue(modificationAuthorizationService.canMoveModifications(List.of(new ModificationMoveInfos(modificationUuid, null, targetCompositeUuid, null))));

        verify(authorizationService).canWrite(List.of(targetCompositeUuid));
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

    private CompositeModificationInfos saveComposite(List<ModificationInfos> children) {
        return (CompositeModificationInfos) networkModificationRepository.saveModifications(UUID.randomUUID(),
                List.of(ModificationEntity.fromDTO(compositeModification(children)))).getFirst();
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
