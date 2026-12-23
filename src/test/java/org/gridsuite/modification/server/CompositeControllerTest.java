/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.ObjectWriter;
import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.iidm.network.Network;
import com.powsybl.network.store.client.NetworkStoreService;
import com.powsybl.network.store.client.PreloadingStrategy;
import com.powsybl.ws.commons.security.restclient.RestClientAuthorizationService;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.CompositeModificationInfos;
import org.gridsuite.modification.dto.EquipmentAttributeModificationInfos;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.dto.ModificationReferenceInfos;
import org.gridsuite.modification.server.dto.*;
import org.gridsuite.modification.server.entities.CompositeModificationEntity;
import org.gridsuite.modification.server.entities.ModificationContainerType;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.error.ModificationBusinessErrorCode;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.gridsuite.modification.server.repositories.CompositeModificationRepository;
import org.gridsuite.modification.server.repositories.ModificationRepository;
import org.gridsuite.modification.server.repositories.NetworkModificationRepository;
import org.gridsuite.modification.server.service.DirectoryService;
import org.gridsuite.modification.server.service.NetworkModificationService;
import org.gridsuite.modification.server.service.NotificationService;
import org.gridsuite.modification.server.service.ReportService;
import org.gridsuite.modification.server.utils.ApiUtils;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.gridsuite.modification.server.utils.TestUtils;
import org.gridsuite.modification.server.utils.elasticsearch.DisableElasticsearch;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.stubbing.Answer;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.webmvc.test.autoconfigure.AutoConfigureMockMvc;
import org.springframework.cloud.stream.binder.test.OutputDestination;
import org.springframework.data.util.Pair;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.messaging.Message;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.test.context.bean.override.mockito.MockitoSpyBean;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.MvcResult;
import org.springframework.test.web.servlet.request.MockHttpServletRequestBuilder;
import org.springframework.web.client.HttpClientErrorException;

import java.util.*;
import java.util.stream.Stream;

import static org.gridsuite.modification.ModificationType.COMPOSITE_MODIFICATION;
import static org.gridsuite.modification.server.NetworkModificationController.HEADER_USER_ID;
import static org.gridsuite.modification.server.modifications.AbstractNetworkModificationTest.URI_NETWORK_MODIF_GET_PUT;
import static org.gridsuite.modification.server.utils.NetworkCreation.VARIANT_ID;
import static org.gridsuite.modification.server.utils.TestUtils.runRequestAsync;
import static org.gridsuite.modification.server.utils.assertions.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.*;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * @author Mathieu Deharbe <mathieu.deharbe at rte-france.com>
 */
@AutoConfigureMockMvc
@SpringBootTest
@ContextConfigurationWithTestChannel
@DisableElasticsearch
class CompositeControllerTest {
    private static final UUID TEST_NETWORK_ID = UUID.fromString("7928181c-7977-4592-ba19-88027e4254e4");
    private static final String TEST_USER_ID = "userId";
    private static final UUID TEST_GROUP_ID = UUID.randomUUID();
    private static final UUID TEST_GROUP2_ID = UUID.randomUUID();
    private static final String URI_COMPOSITE_NETWORK_MODIF_BASE = "/v1/network-composite-modifications";
    private static final String URI_GET_CONTAINER_NETWORK_MODIFICATIONS = "/v1/containers/{containerUuid}/network-modifications";
    private static final String URI_NETWORK_MODIF_BASE = "/v1/network-modifications";
    private static final String URI_NETWORK_MODIF_MOVE = "/v1/groups/{groupUuid}/network-modifications/move";

    @Autowired
    private MockMvc mockMvc;

    private ObjectWriter objectWriter;

    @Autowired
    private NetworkModificationRepository networkModificationRepository;

    @Autowired
    private ModificationRepository modificationRepository;

    @Autowired
    private CompositeModificationRepository compositeRepository;

    @Autowired
    private NetworkModificationService networkModificationService;

    @MockitoBean
    private ReportService reportService;

    @MockitoBean
    private DirectoryService directoryService;

    @MockitoBean
    private RestClientAuthorizationService authorizationService;

    @Autowired
    private ObjectMapper mapper;

    @MockitoBean
    private NetworkStoreService networkStoreService;

    @MockitoSpyBean
    private NotificationService notificationService;

    @Autowired
    private OutputDestination output;

    @Value("${spring.cloud.stream.bindings.publishCompositeLinks-out-0.destination}")
    private String compositeReferenceDestination;

    private Network network;

    @BeforeEach
    void setUp() {
        objectWriter = mapper.writer().withDefaultPrettyPrinter();
        network = NetworkCreation.create(TEST_NETWORK_ID, true);
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_ID), nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> network);
        when(networkStoreService.networkExists(any(UUID.class))).thenReturn(true);
        when(authorizationService.canWrite(anyList())).thenReturn(true);
        networkModificationRepository.deleteAll();
    }

    @AfterEach
    void tearOff() {
        // clean DB
        networkModificationRepository.deleteAll();
    }

    /** Body of the move endpoint: one move per modification (a null composite designates the group), with no application context. */
    private String getJsonBodyMove(List<UUID> modificationUuids, UUID sourceCompositeUuid, UUID targetCompositeUuid, UUID insertBeforeUuid) throws JsonProcessingException {
        List<ModificationMoveInfos> moves = modificationUuids.stream()
                .map(uuid -> new ModificationMoveInfos(uuid, sourceCompositeUuid, targetCompositeUuid, insertBeforeUuid))
                .toList();
        return mapper.writeValueAsString(Pair.of(moves, List.of()));
    }

    @Test
    void testSplit() throws Exception {
        // Insert some switch modifications in the group
        int modificationsNumber = 2;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);
        assertEquals(modificationsNumber, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // Create a composite modification with the switch modification
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult;
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        ModificationInfos compositeModificationInfos = CompositeModificationInfos.builder()
                .modificationsInfos(modificationList)
                .name("composite name 1")
                .build();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertThat(networkModificationRepository.getModificationInfo(compositeModificationUuid)).recursivelyEquals(compositeModificationInfos);

        List<ModificationInfos> modificationInfosList = networkModificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(modificationsNumber, modificationInfosList.size());

        // get the composite modification (metadata only)
        List<ModificationInfos> compositeModificationContent = getContainerModifications(compositeModificationUuid, true);
        assertEquals(modificationsNumber, compositeModificationContent.size());
        for (int i = 0; i < modificationUuids.size(); i++) {
            assertEquals(modificationInfosList.get(i).getMessageValues(), compositeModificationContent.get(i).getMessageValues());
        }
        assertNotNull(compositeModificationContent.getFirst().getMessageType());
        assertNotNull(compositeModificationContent.getFirst().getMessageValues());
        assertNull(((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentAttributeName());
        assertNull(((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentAttributeValue());

        // get the composite modification (complete data)
        checkCompositeModificationContent(getContainerModifications(compositeModificationUuid, false));

        // Insert the composite modification in the group
        final String bodyJson = getJsonBodyModificationCompositeToBeInserted(
                List.of(new CompositeInfos(compositeModificationUuid, "random name", false, "description")));
        mvcResult = runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=SPLIT")
                        .content(bodyJson)
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        assertApplicationStatusOK(mvcResult);

        List<ModificationInfos> newModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(modificationsNumber * 2, newModificationList.size());
        List<UUID> newModificationUuidList = newModificationList.stream().map(ModificationInfos::getUuid).toList();
        assertEquals(modificationUuids.getFirst(), newModificationUuidList.getFirst());
        assertThat(modificationList.getFirst()).recursivelyEquals(newModificationList.get(modificationsNumber));
    }

    @Test
    void testCreateCompositeOnlyKeepsTheApplicabilitiesOfTheGivenTags() throws Exception {
        List<UUID> modificationUuids = createSomeSwitchModifications(TEST_GROUP_ID, 2).stream().map(ModificationInfos::getUuid).toList();
        networkModificationRepository.updateRootNetworkApplicability(modificationUuids, "PH1", false);
        networkModificationRepository.updateRootNetworkApplicability(modificationUuids, "PH2", false);

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), UUID.class);

        assertEquals(List.of(Map.of("PH1", false), Map.of("PH1", false)), networkModificationRepository.getModifications(compositeUuid, true)
                .stream().map(ModificationInfos::getApplicabilityByRootNetworkTag).toList());
    }

    @Test
    void testCreateCompositeKeepsDescription() throws Exception {
        List<UUID> modificationUuids = createSomeSwitchModifications(TEST_GROUP_ID, 1).stream().map(ModificationInfos::getUuid).toList();

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1")
                        .queryParam("name", "composite name").queryParam("description", "composite description")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), UUID.class);

        CompositeModificationInfos composite = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(compositeUuid);
        assertEquals("composite name", composite.getName());
        assertEquals("composite description", composite.getDescription());
    }

    @Test
    void testInsert() throws Exception {
        // Insert some switch modifications in the group
        int modificationsNumber = 2;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);

        // Create a composite modification with the switch modification
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult;
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        List<ModificationInfos> modificationInfosList = networkModificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(modificationsNumber, modificationInfosList.size());

        // Insert the composite modification in the group
        final String bodyJson = getJsonBodyModificationCompositeToBeInserted(
                List.of(new CompositeInfos(compositeModificationUuid, "random name", false, "description")));

        // insert the same composite modification inside as a complete composite, not split into regular network modifications
        mvcResult = runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                        .content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk()
        );
        assertApplicationStatusOK(mvcResult);
        List<ModificationInfos> newModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(modificationsNumber + 1, newModificationList.size());
        CompositeModificationInfos insertedComposite = (CompositeModificationInfos) newModificationList.stream().filter(modificationInfos ->
                modificationInfos.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        assertNotNull(insertedComposite);
        checkCompositeModificationContent(insertedComposite.getModificationsInfos());
    }

    @Test
    void testInsertSharedComposite() throws Exception {
        int modificationsNumber = 2;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        String bodyJson = getJsonBodyModificationCompositeToBeInserted(
                List.of(new CompositeInfos(compositeModificationUuid, "shared composite", true, "description")));

        runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                        .content(bodyJson)
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        List<ModificationInfos> newModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(modificationsNumber + 1, newModificationList.size());

        ModificationReferenceInfos insertedReference = assertInstanceOf(
                ModificationReferenceInfos.class,
                newModificationList.getLast()
        );
        assertEquals(compositeModificationUuid, insertedReference.getReferencedId());
        assertEquals(ModificationReferenceInfos.Type.COMPOSITE, insertedReference.getReferenceType());
        assertEquals("description", insertedReference.getDescription());

        CompositeModificationInfos referencedComposite = assertInstanceOf(
                CompositeModificationInfos.class,
                insertedReference.getReferencedInfos()
        );
        assertEquals(compositeModificationUuid, referencedComposite.getUuid());
        checkCompositeModificationContent(referencedComposite.getModificationsInfos());
    }

    @Test
    void testCreateCompositeFromMultiSelectionStoresSelectedReferenceAsCopyKeepingItsDescription() throws Exception {
        // 1. a shared composite S
        List<ModificationInfos> switchMods = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "shared S")
                        .content(mapper.writeValueAsString(switchMods.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sharedCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // 2. share S into the study group as a reference carrying its own description
        runRequestAsync(mockMvc, put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                .content(getJsonBodyModificationCompositeToBeInserted(
                        List.of(new CompositeInfos(sharedCompositeUuid, "shared S", true, "ref description"))))
                .contentType(MediaType.APPLICATION_JSON), status().isOk());
        ModificationReferenceInfos referenceInGroup = (ModificationReferenceInfos) networkModificationRepository
                .getModifications(TEST_GROUP_ID, false).stream()
                .filter(ModificationReferenceInfos.class::isInstance).findFirst().orElseThrow();

        List<ModificationInfos> plainMods = createSomeSwitchModifications(TEST_GROUP2_ID, 1);

        // 3. multi-selection [the reference node in the tree, a plain modification] -> new wrapping composite.
        //    network-modification-server itself resolves the selected reference to the composite it points to and
        //    reuses the reference's own description, so the composite is stored as a plain copy (not a pointing
        //    link) that keeps that description.
        List<UUID> selection = List.of(referenceInGroup.getUuid(), plainMods.getFirst().getUuid());
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "wrapping composite")
                        .content(mapper.writeValueAsString(selection)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID wrappingCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // 4. the wrapping composite has no description of its own; the resolved element is a COMPOSITE copy (not a
        //    reference) carrying the reference's description
        CompositeModificationInfos wrappingComposite = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(wrappingCompositeUuid);
        assertNull(wrappingComposite.getDescription());
        ModificationInfos nestedComposite = wrappingComposite.getModificationsInfos().stream()
                .filter(m -> m.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        assertFalse(nestedComposite instanceof ModificationReferenceInfos, "the selected reference must be stored as a copy, not a link");
        assertEquals("ref description", nestedComposite.getDescription());

        // 5. re-import the wrapping composite into another group -> user description on top, copy keeps "ref description"
        UUID otherGroup = UUID.randomUUID();
        runRequestAsync(mockMvc, put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + otherGroup + "?action=INSERT")
                .content(getJsonBodyModificationCompositeToBeInserted(
                        List.of(new CompositeInfos(wrappingCompositeUuid, "wrapping composite", false, "user description"))))
                .contentType(MediaType.APPLICATION_JSON), status().isOk());
        CompositeModificationInfos reimported = (CompositeModificationInfos) networkModificationRepository
                .getModifications(otherGroup, false).stream()
                .filter(m -> m.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        assertEquals("user description", reimported.getDescription());
        ModificationInfos reimportedNestedComposite = reimported.getModificationsInfos().stream()
                .filter(m -> m.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        assertEquals("ref description", reimportedNestedComposite.getDescription(), "re-imported copy description lost");
    }

    @Test
    void testCreateCompositeFromReferenceAndCompositeKeepsBothDescriptions() throws Exception {
        UUID studyGroup = UUID.randomUUID();

        // shared composite S
        List<ModificationInfos> sMods = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "S")
                        .content(mapper.writeValueAsString(sMods.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // source composite C2
        List<ModificationInfos> c2Mods = createSomeSwitchModifications(TEST_GROUP2_ID, 1);
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "C2")
                        .content(mapper.writeValueAsString(c2Mods.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID c2Uuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // insert into a study group: C2 as non-shared composite with a description, S as shared reference with a description
        runRequestAsync(mockMvc, put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + studyGroup + "?action=INSERT")
                .content(getJsonBodyModificationCompositeToBeInserted(List.of(
                        new CompositeInfos(c2Uuid, "C2", false, "composite description"),
                        new CompositeInfos(sUuid, "S", true, "ref description"))))
                .contentType(MediaType.APPLICATION_JSON), status().isOk());
        List<ModificationInfos> groupMods = networkModificationRepository.getModifications(studyGroup, false);
        ModificationInfos compositeInGroup = groupMods.stream().filter(m -> m.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        ModificationReferenceInfos referenceInGroup = (ModificationReferenceInfos) groupMods.stream().filter(ModificationReferenceInfos.class::isInstance).findFirst().orElseThrow();
        assertEquals("composite description", compositeInGroup.getDescription());
        assertEquals("ref description", referenceInGroup.getDescription());

        // multi-selection -> create wrapper "Both": network-modification-server resolves the reference to S and
        // reuses each selected element's own description (the reference's for S, the composite's own for C2) -
        // no need for the caller to resolve anything or pass descriptions explicitly.
        List<UUID> selection = List.of(referenceInGroup.getUuid(), compositeInGroup.getUuid());
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "Both")
                        .content(mapper.writeValueAsString(selection)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID bothUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        CompositeModificationInfos both = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(bothUuid);
        List<String> nestedDescriptions = both.getModificationsInfos().stream().map(ModificationInfos::getDescription).toList();
        assertTrue(nestedDescriptions.contains("ref description"), "ref copy description lost: " + nestedDescriptions);
        assertTrue(nestedDescriptions.contains("composite description"), "composite copy description lost: " + nestedDescriptions);
    }

    @Test
    void testExtractCompositeModificationToShare() throws Exception {
        int modificationsNumber = 2;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // the composite modification to share is inserted into the group, as a composite of its own
        runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                        .content(getJsonBodyModificationCompositeToBeInserted(
                                List.of(new CompositeInfos(standaloneCompositeUuid, "composite in the study", false, "description"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        UUID compositeInGroupUuid = networkModificationRepository.getModifications(TEST_GROUP_ID, true).getLast().getUuid();

        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeInGroupUuid + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "shared composite"))
                .andExpect(status().isOk())
                .andReturn();

        // the composite modification is shared as it was, keeping its own uuid, and a reference to it took its place
        // in the group
        List<ModificationInfos> newModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(modificationsNumber + 1, newModificationList.size());

        ModificationReferenceInfos reference = assertInstanceOf(ModificationReferenceInfos.class, newModificationList.getLast());
        assertEquals(compositeInGroupUuid, reference.getReferencedId());
        assertEquals(ModificationReferenceInfos.Type.COMPOSITE, reference.getReferenceType());

        // that reference is returned, at the root level of the group
        assertEquals(new ModificationReferenceData(reference.getUuid(), compositeInGroupUuid, null),
                mapper.readValue(mvcResult.getResponse().getContentAsString(), ModificationReferenceData.class));

        CompositeModificationInfos sharedComposite = assertInstanceOf(CompositeModificationInfos.class, reference.getReferencedInfos());
        assertEquals(compositeInGroupUuid, sharedComposite.getUuid());
        assertEquals("shared composite", sharedComposite.getName());
        checkCompositeModificationContent(sharedComposite.getModificationsInfos());

        // sharing a modification which is not a composite one is rejected
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + modificationList.getFirst().getUuid() + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "not a composite"))
                .andExpect(status().isBadRequest());

        // sharing again the composite modification, now out of the group, is rejected
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeInGroupUuid + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "shared twice"))
                .andExpect(status().isNotFound());
    }

    @Test
    void testUpdateDescriptionOfSharedModification() throws Exception {
        int modificationsNumber = 2;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);

        // create modification
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1")
                        .queryParam("name", "composite name")
                        .queryParam("description", "composite description")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // the composite modification to share is inserted into the group, as a composite of its own
        runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                        .content(getJsonBodyModificationCompositeToBeInserted(
                                List.of(new CompositeInfos(standaloneCompositeUuid, "composite name", false, "composite description in the study"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        ModificationInfos compositeInfos = networkModificationRepository.getModifications(TEST_GROUP_ID, true).getLast();
        assertInstanceOf(CompositeModificationInfos.class, compositeInfos);
        assertEquals("composite description in the study", compositeInfos.getDescription());
        UUID compositeInGroupUuid = compositeInfos.getUuid();

        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeInGroupUuid + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "shared composite")
                        .content("shared description")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        // the composite modification is shared as it was, keeping its own uuid, and a reference to it took its place
        // in the group
        List<ModificationInfos> newModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(modificationsNumber + 1, newModificationList.size());

        ModificationReferenceInfos reference = assertInstanceOf(ModificationReferenceInfos.class, newModificationList.getLast());
        assertEquals(compositeInGroupUuid, reference.getReferencedId());
        assertInstanceOf(CompositeModificationInfos.class, reference.getReferencedInfos());
        CompositeModificationInfos compositeModificationInfos = (CompositeModificationInfos) reference.getReferencedInfos();
        assertEquals("shared composite", compositeModificationInfos.getName());
        assertEquals("shared description", compositeModificationInfos.getDescription());
        assertEquals(ModificationReferenceInfos.Type.COMPOSITE, reference.getReferenceType());

        // update metadata of shared composite
        ModificationMetadata metadata = ModificationMetadata.builder().name("new shared composite name").description("new shared description").build();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/" + reference.getUuid().toString() + "/name-and-description")
                        .header("userId", TEST_USER_ID)
                        .content(mapper.writeValueAsString(metadata))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        List<ModificationInfos> updatedModificationList = networkModificationRepository.getModifications(TEST_GROUP_ID, false);
        ModificationReferenceInfos updatedReference = assertInstanceOf(ModificationReferenceInfos.class, updatedModificationList.getLast());
        CompositeModificationInfos updatedCompositeModificationInfos = (CompositeModificationInfos) updatedReference.getReferencedInfos();
        assertEquals("new shared composite name", updatedCompositeModificationInfos.getName());
        assertEquals("new shared description", updatedCompositeModificationInfos.getDescription());
    }

    @Test
    void testExtractNestedCompositeModificationToShare() throws Exception {
        // The tree is group -> composite P -> composite C -> composite G, built from the deepest one up, and we had some other modifications inside the composites
        List<ModificationInfos> sourceModifications = createSomeSwitchModifications(TEST_GROUP2_ID, 2);
        // G (grand child)
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "G")
                        .content(mapper.writeValueAsString(List.of(sourceModifications.getLast().getUuid())))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneGrandChildUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        // C (child)
        List<UUID> childContent = Stream.concat(sourceModifications.stream().map(ModificationInfos::getUuid), Stream.of(standaloneGrandChildUuid)).toList();
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "C")
                        .content(mapper.writeValueAsString(childContent))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneChildUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        // P (parent)
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "P")
                        .content(mapper.writeValueAsString(List.of(standaloneChildUuid, sourceModifications.getFirst().getUuid())))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneParentUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // insert in group
        runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP_ID + "?action=INSERT")
                        .content(getJsonBodyModificationCompositeToBeInserted(
                                List.of(new CompositeInfos(standaloneParentUuid, "P", false, "description"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        // the insertion copies P and everything it contains : the composites of the group have new uuids
        CompositeModificationInfos parentInGroup = (CompositeModificationInfos) networkModificationRepository
                .getModifications(TEST_GROUP_ID, false).stream()
                .filter(modification -> modification.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow();
        UUID childInGroupUuid = parentInGroup.getModificationsInfos().stream()
                .filter(modification -> modification.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow().getUuid();

        // C is shared even though it belongs to P and not directly to the group : the group is reached through P
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + childInGroupUuid + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "shared nested composite"))
                .andExpect(status().isOk())
                .andReturn();

        // P contains the reference to C in its place, and that reference is returned
        CompositeModificationInfos newParentInGroup = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(parentInGroup.getUuid());
        ModificationReferenceInfos reference = assertInstanceOf(ModificationReferenceInfos.class, newParentInGroup.getModificationsInfos().stream()
                .filter(ModificationReferenceInfos.class::isInstance).findFirst().orElseThrow());
        assertEquals(childInGroupUuid, reference.getReferencedId());
        assertEquals(new ModificationReferenceData(reference.getUuid(), childInGroupUuid, parentInGroup.getUuid()),
                mapper.readValue(mvcResult.getResponse().getContentAsString(), ModificationReferenceData.class));
        CompositeModificationInfos sharedComposite = assertInstanceOf(CompositeModificationInfos.class, reference.getReferencedInfos());
        assertEquals("shared nested composite", sharedComposite.getName());
        checkCompositeModificationContent(sharedComposite.getModificationsInfos());

        // P now contains a reference modification : it cannot be shared itself
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + parentInGroup.getUuid() + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "contains a shared one"))
                .andExpect(status().isBadRequest());

        // nor can a composite of another group be shared
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + parentInGroup.getUuid() + "/share")
                        .queryParam("groupUuid", TEST_GROUP2_ID.toString())
                        .queryParam("name", "another group"))
                .andExpect(status().isNotFound());

        // G is now contained by the shared C : walking its containers up no longer reaches the group, since sharing C took
        // it out of P - so G belongs to the shared element and cannot be taken out of it
        UUID grandChildInSharedUuid = sharedComposite.getModificationsInfos().stream()
                .filter(modification -> modification.getType().equals(COMPOSITE_MODIFICATION)).findFirst().orElseThrow().getUuid();
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + grandChildInSharedUuid + "/share")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("name", "contained by a shared one"))
                .andExpect(status().isNotFound());
    }

    private static void checkCompositeModificationContent(List<ModificationInfos> compositeModificationContent) {
        assertEquals("open", ((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentAttributeName());
        assertEquals(Boolean.TRUE, ((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentAttributeValue());
        assertEquals(IdentifiableType.SWITCH, ((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentType());
        assertEquals("v1b1", ((EquipmentAttributeModificationInfos) compositeModificationContent.getFirst()).getEquipmentId());
    }

    private List<ModificationInfos> createSomeSwitchModifications(UUID groupId, int number) throws Exception {
        List<Boolean> openStates = List.of(true, false);
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentId("v1b1")
                .build();
        MvcResult mvcResult;
        for (int i = 0; i < number; i++) {
            switchStatusModificationInfos.setEquipmentAttributeValue(openStates.get(i % 2));
            String bodyJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, VARIANT_ID);
            mvcResult = runRequestAsync(mockMvc, post(URI_NETWORK_MODIF_BASE + "?groupUuid=" + groupId).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
            assertApplicationStatusOK(mvcResult);
        }
        var modificationList = networkModificationRepository.getModifications(groupId, false);
        assertEquals(number, modificationList.size());
        return modificationList;
    }

    private String getJsonBodyModificationCompositeToBeInserted(List<CompositeInfos> modifs) throws JsonProcessingException {
        return TestUtils.getJsonBodyModificationCompositeInfos(modifs, TEST_NETWORK_ID, VARIANT_ID);
    }

    private void assertApplicationStatusOK(MvcResult mvcResult) throws Exception {
        NetworkModificationsResult networkModificationsResult = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, networkModificationsResult.modificationResults().size());
        assertTrue(networkModificationsResult.modificationResults().getFirst().isPresent());
        assertNotEquals(NetworkModificationResult.ApplicationStatus.WITH_ERRORS, networkModificationsResult.modificationResults().getFirst().get().getApplicationStatus());
    }

    @Test
    void testDuplicateCompositeModification() throws Exception {
        // Create a composite modification with the modification
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        List<UUID> modificationUuidList = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult;
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuidList)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Duplicate it without group ownership
        mvcResult = mockMvc.perform(
                        post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/duplication")
                                .content(objectWriter.writeValueAsString(ApiUtils.withoutNewNames(List.of(compositeModificationUuid))))
                                .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();

        Map<UUID, UUID> returnedMap = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, returnedMap.size());
        Optional<Map.Entry<UUID, UUID>> first = returnedMap.entrySet().stream().findFirst();
        assertTrue(first.isPresent());
        Map.Entry<UUID, UUID> returnedIds = first.get();
        UUID returnedSourceId = returnedIds.getKey();
        UUID returnedNewId = returnedIds.getValue();
        assertNotEquals(returnedSourceId, returnedNewId);
        assertEquals(compositeModificationUuid, returnedSourceId);

        ModificationInfos sourceModificationInfos = networkModificationRepository.getModificationInfo(compositeModificationUuid);
        ModificationInfos newModificationInfos = networkModificationRepository.getModificationInfo(returnedNewId);
        // compare duplicate with the source (same data except uuid)
        assertThat(sourceModificationInfos).recursivelyEquals(newModificationInfos);
        // source group has not changed
        List<ModificationInfos> groupModifications = networkModificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL);
        assertEquals(1, groupModifications.size());
        assertEquals(modificationUuidList.getFirst(), groupModifications.getFirst().getUuid());

        // now delete the duplicate modification
        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE)
                        .queryParam("uuids", returnedNewId.toString())
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // source group has not changed
        groupModifications = networkModificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL);
        assertEquals(1, groupModifications.size());
        assertEquals(modificationUuidList.getFirst(), groupModifications.getFirst().getUuid());
        // duplicate has been deleted
        assertEquals(ModificationBusinessErrorCode.MODIFICATION_NOT_FOUND, assertThrows(NetworkModificationServerException.class, ()
            -> networkModificationRepository.getModificationInfo(returnedNewId)).getBusinessErrorCode());
    }

    @Test
    void testDuplicateCompositeModificationsWithNames() throws Exception {
        List<UUID> modificationUuidList = createSomeSwitchModifications(TEST_GROUP_ID, 1).stream().map(ModificationInfos::getUuid).toList();
        UUID firstCompositeUuid = createComposite("composite", modificationUuidList);
        UUID secondCompositeUuid = createComposite("other composite", modificationUuidList);
        CompositeModificationInfos firstSource = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(firstCompositeUuid);
        CompositeModificationInfos secondSource = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(secondCompositeUuid);

        // each composite is duplicated directly with its own new name, or keeps its source name if none is given
        Map<UUID, String> namesBySourceUuid = new HashMap<>();
        namesBySourceUuid.put(firstCompositeUuid, "composite (1)");
        namesBySourceUuid.put(secondCompositeUuid, null);
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/duplication")
                        .content(objectWriter.writeValueAsString(namesBySourceUuid))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        Map<UUID, UUID> returnedMap = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(2, returnedMap.size());

        CompositeModificationInfos firstDuplicate = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(returnedMap.get(firstCompositeUuid));
        assertEquals("composite (1)", firstDuplicate.getName());
        // apart from the name (and uuid), the duplicate has the same data as the source
        firstDuplicate.setName(firstSource.getName());
        assertThat(firstSource).recursivelyEquals(firstDuplicate);
        assertThat(secondSource).recursivelyEquals(networkModificationRepository.getModificationInfo(returnedMap.get(secondCompositeUuid)));

        // the source composites are unchanged
        assertThat(firstSource).recursivelyEquals(networkModificationRepository.getModificationInfo(firstCompositeUuid));
        assertThat(secondSource).recursivelyEquals(networkModificationRepository.getModificationInfo(secondCompositeUuid));
    }

    private UUID createComposite(String name, List<UUID> modificationUuids) throws Exception {
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", name)
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        return mapper.readValue(mvcResult.getResponse().getContentAsString(), UUID.class);
    }

    @Test
    void testUpdateCompositeModificationName() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        assertEquals(1, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // Create a composite modification with the switch modification
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Update the composite modification name
        String newCompositeName = "new composite name";
        ModificationMetadata metadata = ModificationMetadata.builder().name(newCompositeName).build();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/" + compositeModificationUuid + "/name-and-description")
                        .header("userId", TEST_USER_ID)
                        .content(mapper.writeValueAsString(metadata))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        // verify that the composite has not been emptied (modifications_uuids is missing so modifications have been ignored)
        assertEquals(getContainerModifications(compositeModificationUuid, false).size(), modificationList.size());

        // but the name has been updated
        mvcResult = mockMvc.perform(get(URI_NETWORK_MODIF_GET_PUT + compositeModificationUuid))
                .andExpect(status().isOk()).andReturn();
        NetworkModificationResult networkModificationResult = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertNotEquals(NetworkModificationResult.ApplicationStatus.WITH_ERRORS, networkModificationResult.getApplicationStatus());
        String resultAsString = mvcResult.getResponse().getContentAsString();
        CompositeModificationInfos receivedModification = mapper.readValue(resultAsString, new TypeReference<>() { });
        assertEquals(newCompositeName, receivedModification.getName());
    }

    @Test
    void testUpdateCompositeModificationForbiddenOnSharedComposite() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Make composite shared by adding a reference pointing to it
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .referencedId(compositeModificationUuid)
                .stashed(false)
                .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)));

        doThrow(HttpClientErrorException.create(HttpStatus.FORBIDDEN, "Forbidden", null, null, null))
                .when(authorizationService).canWrite(anyList());

        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeModificationUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(List.of())).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
    }

    @Test
    void testUpdateCompositeModification() throws Exception {
        // Insert some switch modifications in the group
        int modificationsNumber = 3;
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, modificationsNumber);
        assertEquals(modificationsNumber, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // Create a composite modification with the switch modifications
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Create new modifications to use in the update
        int newModificationsNumber = 2;
        List<ModificationInfos> newModificationList = createSomeSwitchModifications(TEST_GROUP2_ID, newModificationsNumber);
        List<UUID> newModificationUuids = newModificationList.stream().map(ModificationInfos::getUuid).toList();

        List<UUID> baseCompositeContent = getContainerModifications(compositeModificationUuid, false).stream().map(ModificationInfos::getUuid).toList();

        // Update the composite modification with the new modifications
        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeModificationUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(newModificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        // Check the previously held modifications were deleted
        assertEquals(0, modificationRepository.findAllByIdIn(baseCompositeContent).size());

        // Get the composite modification content and verify it has been updated
        List<ModificationInfos> updatedCompositeContent = getContainerModifications(compositeModificationUuid, false);

        assertEquals(newModificationsNumber, updatedCompositeContent.size());
    }

    @Test
    void testUpdateCompositeModificationWithNonexistentUuid() throws Exception {
        // Try to update a composite modification that doesn't exist
        UUID nonExistentUuid = UUID.randomUUID();
        List<UUID> modificationUuids = List.of(UUID.randomUUID());

        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + nonExistentUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isNotFound());
    }

    @Test
    void testUpdateCompositeModificationWithEmptyList() throws Exception {
        // Create a composite modification with some modifications
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeModificationUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Update the composite with an empty list of modifications
        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeModificationUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(Collections.emptyList())).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        // Verify that the composite now contains no modifications
        List<ModificationInfos> updatedCompositeContent = getContainerModifications(compositeModificationUuid, false);

        assertTrue(updatedCompositeContent.isEmpty());
    }

    @Test
    void testMoveSubModificationWithinComposite() throws Exception {
        // Create 3 switch modifications and a composite containing them
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 3);
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Fetch the actual sub-modification UUIDs as stored inside the composite
        List<UUID> subUuids = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(3, subUuids.size());

        // Move the first sub-modification to the end (no insertBeforeUuid = append)
        // was [0,1,2] → [1,2,0]
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(subUuids.getFirst()), compositeUuid, compositeUuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        List<UUID> orderAfterFirst = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(3, orderAfterFirst.size());
        assertEquals(subUuids.get(1), orderAfterFirst.get(0));
        assertEquals(subUuids.get(2), orderAfterFirst.get(1));
        assertEquals(subUuids.get(0), orderAfterFirst.get(2));

        // Move the last sub-modification before the first using insertBeforeUuid
        // current [1,2,0] → move 0 before 1 → [0,1,2]
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(orderAfterFirst.get(2)), compositeUuid, compositeUuid, orderAfterFirst.get(0)))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        List<UUID> orderAfterSecond = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(3, orderAfterSecond.size());
        assertEquals(subUuids.get(0), orderAfterSecond.get(0));
        assertEquals(subUuids.get(1), orderAfterSecond.get(1));
        assertEquals(subUuids.get(2), orderAfterSecond.get(2));
    }

    @Test
    void testMoveSubModificationFromCompositeToRoot() throws Exception {
        // Create a composite with 2 sub-modifications and add it to the group
        List<ModificationInfos> subMods = createSomeSwitchModifications(TEST_GROUP2_ID, 2);
        List<UUID> subModUuids = subMods.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(subModUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        runRequestAsync(mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/{groupUuid}?action=INSERT", TEST_GROUP_ID)
                        .content(getJsonBodyModificationCompositeToBeInserted(
                                List.of(new CompositeInfos(compositeUuid, "composite", false, "description"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        // Fetch the actual sub-modification UUIDs as stored inside the composite
        List<UUID> actualSubUuids = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(2, actualSubUuids.size());

        int rootSizeBefore = networkModificationRepository.getModifications(TEST_GROUP_ID, true).size();

        // Move first sub-modification from composite to root level (no targetCompositeUuid)
        UUID movingUuid = actualSubUuids.getFirst();
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .queryParam("build", "false")
                        .content(getJsonBodyMove(List.of(movingUuid), compositeUuid, null, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // Composite should now contain only 1 sub-modification
        List<ModificationInfos> compositeContent = getContainerModifications(compositeUuid, true);
        assertEquals(1, compositeContent.size());
        assertEquals(actualSubUuids.get(1), compositeContent.getFirst().getUuid());

        // Root group should have one more modification
        assertEquals(rootSizeBefore + 1, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // The moved modification must now belong to TEST_GROUP_ID (has a group at root level)
        ModificationEntity movedEntity = networkModificationRepository.getModificationEntity(movingUuid);
        assertNotNull(movedEntity.getContainerUuid());
        assertEquals(TEST_GROUP_ID, movedEntity.getContainerUuid());

        // The remaining sub-modification must still have no group (still owned by the composite)
        ModificationEntity remainingEntity = networkModificationRepository.getModificationEntity(actualSubUuids.get(1));
        assertEquals(remainingEntity.getContainerUuid(), compositeUuid);
    }

    @Test
    void testAssembleNetworkModificationsIntoNewComposite() throws Exception {
        // Create 3 root-level modifications in the group
        List<ModificationInfos> rootMods = createSomeSwitchModifications(TEST_GROUP_ID, 3);
        final List<UUID> originalRootModUuids = rootMods.stream().map(ModificationInfos::getUuid).toList();

        assertEquals(3, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // ---- 1. Assemble the first 2 root-level modifications into a new composite
        List<UUID> assembledModificationUuids = originalRootModUuids.subList(0, 2);
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(assembledModificationUuids))
                        .header(HEADER_USER_ID, "user1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();

        UUID firstCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertNotNull(firstCompositeUuid);

        // The root group should now contain the new composite and the remaining non-assembled modification
        List<ModificationInfos> rootModificationsAfterAssemble = networkModificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(2, rootModificationsAfterAssemble.size());
        assertEquals(firstCompositeUuid, rootModificationsAfterAssemble.getFirst().getUuid());
        assertEquals(COMPOSITE_MODIFICATION, rootModificationsAfterAssemble.getFirst().getType());
        assertEquals(originalRootModUuids.get(2), rootModificationsAfterAssemble.get(1).getUuid());

        // The new composite should contain the assembled modifications in the same order
        List<ModificationInfos> compositeContent = getContainerModifications(firstCompositeUuid, true);

        assertEquals(2, compositeContent.size());
        assertEquals(originalRootModUuids.get(0), compositeContent.get(0).getUuid());
        assertEquals(originalRootModUuids.get(1), compositeContent.get(1).getUuid());

        // The new composite must belong to TEST_GROUP_ID at root level
        CompositeModificationEntity firstComposite = compositeRepository.findById(firstCompositeUuid).orElseThrow();
        assertNotNull(firstComposite.getContainerUuid());
        assertEquals(ModificationContainerType.GROUP, networkModificationRepository.getContainerType(firstComposite));
        assertEquals(TEST_GROUP_ID, firstComposite.getContainerUuid());

        // The assembled modifications must no longer belong directly to the group
        ModificationEntity firstAssembledEntity = networkModificationRepository.getModificationEntity(originalRootModUuids.get(0));
        ModificationEntity secondAssembledEntity = networkModificationRepository.getModificationEntity(originalRootModUuids.get(1));
        assertEquals(ModificationContainerType.COMPOSITE, networkModificationRepository.getContainerType(firstAssembledEntity));
        assertEquals(ModificationContainerType.COMPOSITE, networkModificationRepository.getContainerType(secondAssembledEntity));

        // The non-assembled modification must still belong to TEST_GROUP_ID
        ModificationEntity remainingInGroupEntity = networkModificationRepository.getModificationEntity(originalRootModUuids.get(2));
        assertNotNull(remainingInGroupEntity.getContainerUuid());
        assertEquals(ModificationContainerType.GROUP, networkModificationRepository.getContainerType(remainingInGroupEntity));
        assertEquals(TEST_GROUP_ID, remainingInGroupEntity.getContainerUuid());
        assertContiguousOrder(modificationRepository.findAllByContainerId(TEST_GROUP_ID, false));
        assertContiguousOrder(modificationRepository.findAllByContainer(firstCompositeUuid));

        // ---- 2. now assembles a modification which is inside a composite with something that is outside :
        assertNotNull(remainingInGroupEntity.getId());
        assembledModificationUuids = List.of(compositeContent.getFirst().getUuid(), remainingInGroupEntity.getId());
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(assembledModificationUuids))
                        .header(HEADER_USER_ID, "user1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();

        // this new composite will be generated inside the other composite because its first element was inside it
        UUID twodepthCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertNotNull(twodepthCompositeUuid);

        // The root group should now contain the new composite and nothing else
        rootModificationsAfterAssemble = networkModificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(1, rootModificationsAfterAssemble.size());

        // The first composite should contain the new composite, then the other untouched modification
        compositeContent = getContainerModifications(firstCompositeUuid, true);

        assertEquals(2, compositeContent.size());
        assertEquals(twodepthCompositeUuid, compositeContent.get(0).getUuid());
        assertEquals(originalRootModUuids.get(1), compositeContent.get(1).getUuid());

        // The new 2 depth composite must now belong to the first composite, not to a group
        CompositeModificationEntity twoDepthComposite = compositeRepository.findById(twodepthCompositeUuid).orElseThrow();
        assertEquals(ModificationContainerType.COMPOSITE, networkModificationRepository.getContainerType(twoDepthComposite));
        assertTrue(getContainerModifications(firstCompositeUuid, true).stream()
                .map(ModificationInfos::getUuid)
                .anyMatch(twodepthCompositeUuid::equals));

        assertContiguousOrder(modificationRepository.findAllByContainerId(TEST_GROUP_ID, false));
        assertContiguousOrder(modificationRepository.findAllByContainer(firstCompositeUuid));
        assertContiguousOrder(modificationRepository.findAllByContainer(twodepthCompositeUuid));
    }

    @Test
    void testAssembleNetworkModificationsForbiddenOnSharedParentComposite() throws Exception {
        // Create 2 switch modifications and a composite containing them
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sharedCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Make composite shared by adding a reference pointing to it
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .referencedId(sharedCompositeUuid)
                .stashed(false)
                .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)));

        List<UUID> childUuids = getContainerModifications(sharedCompositeUuid, false).stream().map(ModificationInfos::getUuid).toList();

        doThrow(HttpClientErrorException.create(HttpStatus.FORBIDDEN, "Forbidden", null, null, null))
                .when(authorizationService).canWrite(anyList());

        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(childUuids))
                        .header(HEADER_USER_ID, "user1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
    }

    @Test
    void testEditingSharedModificationsChecksThemselves() throws Exception {
        UUID sharedCompositeUuid = insertSharedCompositeInSecondGroup();
        forbidWritingSharedModifications();

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/" + sharedCompositeUuid)
                        .content(mapper.writeValueAsString(CompositeModificationInfos.builder().name("new name").modificationsInfos(List.of()).build()))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/" + sharedCompositeUuid + "/name-and-description")
                        .content(mapper.writeValueAsString(ModificationMetadata.builder().name("new name").build()))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/root-network-applicability")
                        .param("rootNetworkTag", "PH1")
                        .param("applicable", "false")
                        .content(mapper.writeValueAsString(List.of(sharedCompositeUuid)))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());

        verify(authorizationService, times(3)).canWrite(List.of(sharedCompositeUuid));
    }

    @Test
    void testEditingTheContentOfSharedModificationsChecksTheirParentComposites() throws Exception {
        UUID sharedCompositeUuid = insertSharedCompositeInSecondGroup();
        UUID childUuid = getContainerModifications(sharedCompositeUuid, true).getFirst().getUuid();
        // the modification the shared composite was copied from, sitting directly under the group
        UUID groupModificationUuid = networkModificationRepository.getModifications(TEST_GROUP_ID, true).getFirst().getUuid();
        forbidWritingSharedModifications();

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/activation")
                        .param("active", "false")
                        .content(mapper.writeValueAsString(List.of(childUuid)))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .param("stashed", "true")
                        .param("groupUuid", TEST_GROUP2_ID.toString())
                        .param("uuids", childUuid.toString())
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isForbidden());
        // moving out of the shared composite
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(childUuid), sharedCompositeUuid, null, null))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
        // moving into the shared composite
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(groupModificationUuid), null, sharedCompositeUuid, null))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isForbidden());
        verify(authorizationService, times(4)).canWrite(List.of(sharedCompositeUuid));

        // the shared composite itself sits in no composite: nothing to check
        clearInvocations(authorizationService);
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/activation")
                        .param("active", "false")
                        .content(mapper.writeValueAsString(List.of(sharedCompositeUuid)))
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        verifyNoInteractions(authorizationService);
    }

    private void forbidWritingSharedModifications() {
        doThrow(HttpClientErrorException.create(HttpStatus.FORBIDDEN, "Forbidden", null, null, null))
                .when(authorizationService).canWrite(anyList());
    }

    @Test
    void testCompositeReferenceNotifications() throws Exception {
        output.clear();
        UUID sharedModificationUuid = createSomeSwitchModifications(TEST_GROUP2_ID, 1).getFirst().getUuid();
        ModificationInfos referenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(sharedModificationUuid)
                .stashed(false)
                .build();
        UUID referenceUuid = networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(referenceInfo))).getFirst().getUuid();

        // duplicating the group creates a new reference in the target group, notified only once asked for
        UUID duplicatedGroupUuid = UUID.randomUUID();
        mockMvc.perform(post("/v1/groups/{uuid}/duplicate", TEST_GROUP_ID)
                        .header(HEADER_USER_ID, "user1")
                        .param("groupUuid", duplicatedGroupUuid.toString())
                        .param("rootNetworkTags", "PH1"))
                .andExpect(status().isOk());
        assertNull(output.receive(1000, compositeReferenceDestination));
        mockMvc.perform(post("/v1/groups/sharing-links")
                .header(HEADER_USER_ID, "user1")
                .content(mapper.writeValueAsString(List.of(duplicatedGroupUuid)))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());
        UUID duplicatedReferenceUuid = networkModificationRepository.getModifications(duplicatedGroupUuid, true).getFirst().getUuid();
        assertReferenceNotification(SharingLinkAction.CREATE, duplicatedGroupUuid, "user1",
                List.of(new ModificationReferenceData(duplicatedReferenceUuid, sharedModificationUuid, null)));

        // assembling the reference into a composite moves it into that composite
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .header(HEADER_USER_ID, "user3")
                        .content(mapper.writeValueAsString(List.of(referenceUuid)))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), UUID.class);
        assertReferenceNotification(SharingLinkAction.UPDATE, TEST_GROUP_ID, "user3",
                List.of(new ModificationReferenceData(referenceUuid, sharedModificationUuid, compositeUuid)));

        // stashing the composite deletes the reference it holds
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user2")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", compositeUuid.toString())
                        .queryParam("stashed", "true"))
                .andExpect(status().isOk());
        assertReferenceNotification(SharingLinkAction.DELETE, TEST_GROUP_ID, "user2",
                List.of(new ModificationReferenceData(referenceUuid, sharedModificationUuid, null)));

        // restoring the composite doesn't bring the deleted reference back
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user2")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", compositeUuid.toString())
                        .queryParam("stashed", "false"))
                .andExpect(status().isOk());
        assertNull(output.receive(1000, compositeReferenceDestination));

        // deleting a group deletes all its references
        mockMvc.perform(delete("/v1/groups/{uuid}", duplicatedGroupUuid)
                        .header(HEADER_USER_ID, "user4"))
                .andExpect(status().isOk());
        assertReferenceNotification(SharingLinkAction.DELETE, duplicatedGroupUuid, "user4",
                List.of(new ModificationReferenceData(duplicatedReferenceUuid, sharedModificationUuid, null)));
    }

    private void assertReferenceNotification(SharingLinkAction action, UUID groupUuid, String userId, List<ModificationReferenceData> expectedReferences) throws Exception {
        Message<byte[]> message = output.receive(1000, compositeReferenceDestination);
        assertNotNull(message);
        assertEquals(action.name(), String.valueOf(message.getHeaders().get(NotificationService.HEADER_ACTION)));
        assertEquals(groupUuid.toString(), String.valueOf(message.getHeaders().get(NotificationService.HEADER_GROUP_UUID)));
        assertEquals(userId, message.getHeaders().get(NotificationService.HEADER_USER_ID));
        assertEquals(expectedReferences, mapper.readValue(message.getPayload(), new TypeReference<List<ModificationReferenceData>>() { }));
    }

    @Test
    void testNotificationWhenSharedModificationUpdated() throws Exception {
        // Create a switch modification directly in the group, then assemble it into a composite
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID leafUuid = modificationList.getFirst().getUuid();

        // Create a shared composite modification with the switch modification
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(leafUuid)))
                        .header(HEADER_USER_ID, "user1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sharedCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a modification reference to shared composite modification
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedId(sharedCompositeUuid)
            .stashed(false)
            .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo))).getFirst();

        // Editing the leaf while it is nested in the composite must notify directory-server
        EquipmentAttributeModificationInfos leafUpdate = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentId("v1b1")
                .equipmentAttributeValue(true)
                .build();
        mockMvc.perform(put(URI_NETWORK_MODIF_GET_PUT + leafUuid)
                        .content(mapper.writeValueAsString(leafUpdate))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        verify(notificationService).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);
    }

    @Test
    void testNotificationWhenModificationMovedOutOfSharedComposite() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID leafUuid = modificationList.getFirst().getUuid();
        UUID sharedCompositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a modification reference to the composite, making it shared
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedId(sharedCompositeUuid)
            .stashed(false)
            .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)));

        // Moving a leaf out of the shared composite, to the group root, must notify directory-server
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .queryParam("build", "false")
                        .content(getJsonBodyMove(List.of(leafUuid), sharedCompositeUuid, null, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        assertNull(modificationRepository.findCompositeContainerIdByModificationId(leafUuid));
        verify(notificationService).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);
    }

    @Test
    void testNotificationWhenModificationMovedThroughReference() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID leafUuid = modificationList.getFirst().getUuid();
        UUID sharedCompositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a modification reference to the composite, making it shared
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedId(sharedCompositeUuid)
            .stashed(false)
            .build();
        UUID referenceUuid = networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)))
            .getFirst().getUuid();

        // Reordering inside the shared composite, designated by the reference, must notify directory-server
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .queryParam("build", "false")
                        .content(getJsonBodyMove(List.of(leafUuid), referenceUuid, referenceUuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        verify(notificationService).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);

        // Moving a leaf out of the shared composite, designated by the reference, must notify directory-server
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .queryParam("build", "false")
                        .content(getJsonBodyMove(List.of(leafUuid), referenceUuid, null, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertNull(modificationRepository.findCompositeContainerIdByModificationId(leafUuid));
        verify(notificationService, times(2)).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);
    }

    @Test
    void testNotificationWhenModificationStashedFromSharedComposite() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID leafUuid = modificationList.getFirst().getUuid();
        UUID sharedCompositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a modification reference to the composite, making it shared
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedId(sharedCompositeUuid)
            .stashed(false)
            .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)));

        // Stashing a leaf moves it out of the shared composite : directory-server must be notified
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", leafUuid.toString())
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        assertNull(modificationRepository.findCompositeContainerIdByModificationId(leafUuid));
        verify(notificationService).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);
    }

    @Test
    void testNotificationWhenSharedCompositeReplaced() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID sharedCompositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(modificationList.getFirst().getUuid())))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a modification reference to the composite, making it shared
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
            .referencedId(sharedCompositeUuid)
            .stashed(false)
            .build();
        networkModificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo)));

        // Replacing the content of a shared composite must notify directory-server
        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + sharedCompositeUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(List.of(modificationList.getLast().getUuid()))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        verify(notificationService).emitElementUpdated(sharedCompositeUuid, TEST_USER_ID);
    }

    @Test
    void testReplacedContentIsAssociatedWithTheRootNetworksOfTheComposite() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID compositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(modificationList.getFirst().getUuid())))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });
        networkModificationRepository.updateRootNetworkApplicability(List.of(compositeUuid), "PH1", false);
        networkModificationRepository.updateRootNetworkApplicability(List.of(compositeUuid), "PH2", true);

        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(List.of(modificationList.getLast().getUuid()))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        assertEquals(List.of(Map.of("PH1", true, "PH2", true)), networkModificationRepository.getModifications(compositeUuid, true).stream()
                        .map(ModificationInfos::getApplicabilityByRootNetworkTag).toList(),
                "The new content is associated with every root network the composite is, applicable on all of them");
    }

    @Test
    void testDeleteRootNetworkTagsOfAComposite() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID compositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(modificationList.getFirst().getUuid())))
                        .header(HEADER_USER_ID, "user1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });
        networkModificationRepository.updateRootNetworkApplicability(List.of(compositeUuid), "PH1", false);
        networkModificationRepository.updateRootNetworkApplicability(List.of(compositeUuid), "PH2", false);

        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE + "/root-network-tag")
                        .queryParam("uuids", compositeUuid.toString())
                        .queryParam("rootNetworkTags", "PH1"))
                .andExpect(status().isOk());

        assertEquals(Map.of("PH2", false), networkModificationRepository.getModificationInfo(compositeUuid).getApplicabilityByRootNetworkTag(),
                "A modification given by its uuid loses the deleted root network tag, and only that one");
    }

    @Test
    void testNoNotificationWhenNotSharedCompositeReplaced() throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID compositeUuid = mapper.readValue(mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(modificationList.getFirst().getUuid())))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });

        // The composite is not referenced anywhere : nothing to notify
        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(List.of(modificationList.getLast().getUuid()))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        verify(notificationService, never()).emitElementUpdated(any(), any());
    }

    @Test
    void testNoNotificationWhenModificationUpdated() throws Exception {
        // A modification sitting directly under a group is not nested in any composite : nothing to notify
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID leafUuid = modificationList.getFirst().getUuid();

        EquipmentAttributeModificationInfos leafUpdate = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentId("v1b1")
                .equipmentAttributeValue(true)
                .build();
        mockMvc.perform(put(URI_NETWORK_MODIF_GET_PUT + leafUuid)
                        .content(mapper.writeValueAsString(leafUpdate))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        verifyNoInteractions(notificationService);
    }

    @Test
    void testExpandToLeafUuidsNestedComposites() throws Exception {
        // Build nested structure: outerComposite → [innerComposite → [leaf1, leaf2], leaf3]
        List<ModificationInfos> innerLeafs = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        List<UUID> innerLeafUuids = innerLeafs.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(innerLeafUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID innerCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Fetch actual sub-UUIDs of the inner composite
        List<UUID> actualInnerSubUuids = getContainerModifications(innerCompositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(2, actualInnerSubUuids.size());

        List<ModificationInfos> outerLeafs = createSomeSwitchModifications(TEST_GROUP2_ID, 1);
        UUID leaf3RootUuid = outerLeafs.getFirst().getUuid();

        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(List.of(innerCompositeUuid, leaf3RootUuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID outerCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Fetch actual sub-UUIDs of the outer composite (includes innerComposite and leaf3 copies)
        List<ModificationInfos> outerSubMods = getContainerModifications(outerCompositeUuid, true);
        assertEquals(2, outerSubMods.size());

        // Identify the inner composite copy and the leaf copy by their type
        UUID actualInnerCompositeUuid = outerSubMods.stream()
                .filter(m -> COMPOSITE_MODIFICATION == m.getType())
                .map(ModificationInfos::getUuid)
                .findFirst().orElseThrow();
        UUID actualLeaf3Uuid = outerSubMods.stream()
                .filter(m -> COMPOSITE_MODIFICATION != m.getType())
                .map(ModificationInfos::getUuid)
                .findFirst().orElseThrow();

        // Fetch actual sub-UUIDs of the inner composite as nested under the outer composite
        List<UUID> actualNestedInnerSubUuids = getContainerModifications(actualInnerCompositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(2, actualNestedInnerSubUuids.size());

        // Expanding the outer composite should recursively include all nested UUIDs
        mvcResult = mockMvc.perform(get(URI_COMPOSITE_NETWORK_MODIF_BASE + "/children-uuids")
                        .queryParam("uuids", outerCompositeUuid.toString()))
                .andExpect(status().isOk()).andReturn();
        Set<UUID> result = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        assertTrue(result.contains(outerCompositeUuid));
        assertTrue(result.contains(actualInnerCompositeUuid));
        assertTrue(result.containsAll(actualNestedInnerSubUuids));
        assertTrue(result.contains(actualLeaf3Uuid));
        assertEquals(5, result.size());
    }

    @Test
    void testMoveSubModificationFromRootToComposite() throws Exception {
        // Create 1 root-level modification and a composite with 1 sub-modification in the same group
        List<ModificationInfos> rootMods = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID rootModUuid = rootMods.getFirst().getUuid();

        List<ModificationInfos> subMods = createSomeSwitchModifications(TEST_GROUP2_ID, 1);
        List<UUID> subModUuids = subMods.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(subModUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        runRequestAsync(mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/{groupUuid}?action=INSERT", TEST_GROUP_ID)
                        .content(getJsonBodyModificationCompositeToBeInserted(List.of(new CompositeInfos(compositeUuid, "composite", false, "description"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        // Fetch actual sub-modification UUID inside the composite (copy created by INSERT)
        List<UUID> actualSubUuids = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(1, actualSubUuids.size());

        int rootSizeBefore = networkModificationRepository.getModifications(TEST_GROUP_ID, true).size();

        // Move root-level modification into the composite (origin = root group), append at end
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(rootModUuid), null, compositeUuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // Composite should now contain 2 sub-modifications; moved mod is appended at the end
        List<UUID> newSubUuids = getContainerModifications(compositeUuid, true).stream().map(ModificationInfos::getUuid).toList();
        assertEquals(2, newSubUuids.size());
        assertEquals(actualSubUuids.getFirst(), newSubUuids.get(0));
        assertEquals(rootModUuid, newSubUuids.get(1));

        // Root group should have one less modification
        assertEquals(rootSizeBefore - 1, networkModificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // The moved modification must now have no group (owned by the composite, not the group)
        ModificationEntity movedEntity = networkModificationRepository.getModificationEntity(rootModUuid);
        assertEquals(movedEntity.getContainerUuid(), compositeUuid);
    }

    @Test
    void testMoveSubModificationCycleDetection() throws Exception {
        // Build a 4-level structure using multiple children to prevent unwrapping:
        //   composite0 → [composite1 → [composite2 → [composite3 → [leaf]], leaf2], leaf3]
        List<ModificationInfos> leafMods = createSomeSwitchModifications(TEST_GROUP_ID, 3);
        UUID leaf1Uuid = leafMods.get(0).getUuid();
        UUID leaf2Uuid = leafMods.get(1).getUuid();
        UUID leaf3Uuid = leafMods.get(2).getUuid();

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(List.of(leaf1Uuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID composite3Uuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 2")
                        .content(mapper.writeValueAsString(List.of(composite3Uuid, leaf2Uuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID composite2Uuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 3")
                        .content(mapper.writeValueAsString(List.of(composite2Uuid, leaf3Uuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID composite1Uuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        List<ModificationInfos> extraLeafs = createSomeSwitchModifications(TEST_GROUP2_ID, 1);
        UUID leaf4Uuid = extraLeafs.getFirst().getUuid();

        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 4")
                        .content(mapper.writeValueAsString(List.of(composite1Uuid, leaf4Uuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID composite0Uuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        UUID actualComposite1Uuid = getContainerModifications(composite0Uuid, true).stream()
                .filter(m -> COMPOSITE_MODIFICATION == m.getType()).map(ModificationInfos::getUuid).findFirst().orElseThrow();

        UUID actualComposite2Uuid = getContainerModifications(actualComposite1Uuid, true).stream()
                .filter(m -> COMPOSITE_MODIFICATION == m.getType()).map(ModificationInfos::getUuid).findFirst().orElseThrow();

        UUID actualComposite3Uuid = getContainerModifications(actualComposite2Uuid, true).stream()
                .filter(m -> COMPOSITE_MODIFICATION == m.getType()).map(ModificationInfos::getUuid).findFirst().orElseThrow();

        // Case 1: direct child — move composite1 into composite2 (direct child of composite1)
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(actualComposite1Uuid), composite0Uuid, actualComposite2Uuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isBadRequest());

        // Case 2: recursive — move composite1 into composite3 (grandchild of composite1)
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(actualComposite1Uuid), composite0Uuid, actualComposite3Uuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isBadRequest());

        // Case 3: self — move composite1 into itself
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(actualComposite1Uuid), composite0Uuid, actualComposite1Uuid, null))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isBadRequest());
    }

    @Test
    void testMovingAReferenceIntoTheSharedCompositeItPointsToIsRefused() throws Exception {
        UUID referenceUuid = shareACompositeOfTheGroup(TEST_GROUP_ID, "shared composite");

        // moving the reference into its own target: the target is designated through the reference itself, so it
        // resolves to the shared composite, which would then contain a reference to itself
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(referenceUuid), null, referenceUuid, null))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isBadRequest());
    }

    @Test
    void testMovingAReferenceIntoASharedCompositeThatAlreadyReachesItIsRefused() throws Exception {
        UUID referenceToA = shareACompositeOfTheGroup(TEST_GROUP_ID, "shared A");
        UUID referenceToB = shareACompositeOfTheGroup(TEST_GROUP2_ID, "shared B");

        // A ends up containing a reference to B: allowed, nothing loops yet
        runRequestAsync(
                mockMvc,
                put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .queryParam("originGroupUuid", TEST_GROUP2_ID.toString())
                        .content(getJsonBodyMove(List.of(referenceToB), null, referenceToA, null))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        // moving the reference to A into B closes the loop A → B → A
        mockMvc.perform(put(URI_NETWORK_MODIF_MOVE, TEST_GROUP_ID)
                        .content(getJsonBodyMove(List.of(referenceToA), null, referenceToB, null))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isBadRequest());
    }

    @Test
    void testAssemblingAReferenceIntoItsOwnTargetIsRefused() throws Exception {
        UUID referenceUuid = shareACompositeOfTheGroup(TEST_GROUP_ID, "shared composite");
        UUID sharedCompositeUuid = assertInstanceOf(ModificationReferenceInfos.class,
                networkModificationRepository.getModifications(TEST_GROUP_ID, false, true).getLast()).getReferencedId();
        UUID childOfTheSharedComposite = networkModificationRepository.getModifications(sharedCompositeUuid, true, false).getFirst().getUuid();

        // the new composite is created in the container of the first assembled modification, here the shared composite
        // itself: assembling the reference into it would make the shared composite contain a reference to itself
        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/")
                        .content(mapper.writeValueAsString(List.of(childOfTheSharedComposite, referenceUuid)))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isBadRequest());
    }

    /**
     * Puts a composite in {@code groupUuid}, shares it under {@code sharedName}, and returns the uuid of the reference that
     * took its place in the group. The shared composite keeps the uuid the composite had in the group.
     */
    private UUID shareACompositeOfTheGroup(UUID groupUuid, String sharedName) throws Exception {
        List<ModificationInfos> modificationList = createSomeSwitchModifications(groupUuid, 2);

        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("name", "composite name")
                        .content(mapper.writeValueAsString(modificationList.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        UUID standaloneCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        runRequestAsync(
                mockMvc,
                put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + groupUuid + "?action=INSERT")
                        .content(getJsonBodyModificationCompositeToBeInserted(
                                List.of(new CompositeInfos(standaloneCompositeUuid, "composite in the study", false, "description"))))
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        UUID compositeInGroupUuid = networkModificationRepository.getModifications(groupUuid, true, true).getLast().getUuid();

        mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeInGroupUuid + "/share")
                        .queryParam("groupUuid", groupUuid.toString())
                        .queryParam("name", sharedName))
                .andExpect(status().isOk());

        return networkModificationRepository.getModifications(groupUuid, true, true).getLast().getUuid();
    }

    @Test
    void testCreateCompositeFromSingleCompositeDoesNotWrap() throws Exception {
        // Create a composite modification
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        List<UUID> modificationUuids = modificationList.stream().map(ModificationInfos::getUuid).toList();
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(modificationUuids)).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID compositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // Create a new composite from that single composite — must not wrap
        mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite name 1")
                        .content(mapper.writeValueAsString(List.of(compositeUuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID resultUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // The result must be a composite (not wrapped in another composite)
        ModificationInfos resultInfos = networkModificationRepository.getModificationInfo(resultUuid);
        assertInstanceOf(CompositeModificationInfos.class, resultInfos);

        // Its direct children must be the 2 leaf modifications, not another composite layer
        List<ModificationInfos> children = ((CompositeModificationInfos) resultInfos).getModificationsInfos();
        assertEquals(2, children.size());
        children.forEach(child -> assertFalse(child instanceof CompositeModificationInfos));
    }

    @Test
    void testReplaceCompositeWithSingleCompositeDoesNotWrap() throws Exception {
        UUID compositeUuid = createComposite(createSomeSwitchModifications(TEST_GROUP_ID, 1));
        UUID sourceCompositeUuid = createComposite(createSomeSwitchModifications(TEST_GROUP2_ID, 2));

        // Replace the content of the first composite with the single second composite — must not wrap
        mockMvc.perform(put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/" + compositeUuid + "/replace")
                        .param("name", "new name")
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(List.of(sourceCompositeUuid))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        CompositeModificationInfos resultInfos = (CompositeModificationInfos) networkModificationRepository.getModificationInfo(compositeUuid);
        assertEquals("new name", resultInfos.getName());
        List<ModificationInfos> children = resultInfos.getModificationsInfos();
        assertEquals(2, children.size());
        children.forEach(child -> assertFalse(child instanceof CompositeModificationInfos));
    }

    private UUID createComposite(List<ModificationInfos> modifications) throws Exception {
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "composite")
                        .content(mapper.writeValueAsString(modifications.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        return mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
    }

    private static void assertContiguousOrder(List<ModificationEntity> modifications) {
        List<ModificationEntity> sorted = modifications.stream()
                .sorted(Comparator.comparingInt(ModificationEntity::getModificationsOrder))
                .toList();
        for (int i = 0; i < sorted.size(); i++) {
            assertEquals(i, sorted.get(i).getModificationsOrder(),
                    "gap or duplicate at index " + i + " for modification " + sorted.get(i).getId());
        }
    }

    @Test
    void testHasReferences() throws Exception {
        insertSharedCompositeInSecondGroup();

        assertFalse(hasReferences(TEST_GROUP_ID));
        assertTrue(hasReferences(TEST_GROUP2_ID));
        assertTrue(hasReferences(TEST_GROUP_ID, TEST_GROUP2_ID));
    }

    @Test
    void testGetContainersWithReferences() throws Exception {
        insertSharedCompositeInSecondGroup();

        List<UUID> containersWithReferenceModifications = mapper.readValue(mockMvc.perform(post("/v1/containers/reference-modifications")
                        .content(mapper.writeValueAsString(List.of(TEST_GROUP_ID, TEST_GROUP2_ID))).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(List.of(TEST_GROUP2_ID), containersWithReferenceModifications);
    }

    @Test
    void testReferencedModificationsWriteAccess() throws Exception {
        UUID sharedCompositeUuid = insertSharedCompositeInSecondGroup();
        UUID otherSharedCompositeUuid = insertSharedCompositeInSecondGroup(networkModificationRepository.getModifications(TEST_GROUP_ID, false));

        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID)))
                .thenReturn(Map.of(sharedCompositeUuid, PermissionType.READ, otherSharedCompositeUuid, PermissionType.READ));
        assertEquals(SharedModificationsWriteAccess.NONE_WRITABLE, getReferencedModificationsWriteAccess(TEST_GROUP2_ID));

        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID)))
                .thenReturn(Map.of(sharedCompositeUuid, PermissionType.READ, otherSharedCompositeUuid, PermissionType.WRITE));
        assertEquals(SharedModificationsWriteAccess.SOME_WRITABLE, getReferencedModificationsWriteAccess(TEST_GROUP2_ID));

        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID)))
                .thenReturn(Map.of(sharedCompositeUuid, PermissionType.WRITE, otherSharedCompositeUuid, PermissionType.WRITE));
        assertEquals(SharedModificationsWriteAccess.ALL_WRITABLE, getReferencedModificationsWriteAccess(TEST_GROUP2_ID));

        // a container pointing at no shared modification does not even need the permission to be checked
        clearInvocations(directoryService);
        assertEquals(SharedModificationsWriteAccess.NO_SHARED_MODIFICATION, getReferencedModificationsWriteAccess(TEST_GROUP_ID));
        verifyNoInteractions(directoryService);
    }

    private SharedModificationsWriteAccess getReferencedModificationsWriteAccess(UUID containerUuid) throws Exception {
        return mapper.readValue(mockMvc.perform(get("/v1/containers/references/write-access")
                        .queryParam("uuids", containerUuid.toString())
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), SharedModificationsWriteAccess.class);
    }

    @Test
    void testRootNetworkTagsAllowedByTheSharedModificationsTheUserCannotWriteOn() throws Exception {
        UUID sharedCompositeUuid = insertSharedCompositeInSecondGroup();
        UUID referenceUuid = networkModificationRepository.getModifications(TEST_GROUP2_ID, true).getLast().getUuid();
        UUID childUuid = ((CompositeModificationInfos) networkModificationRepository.getModificationInfo(sharedCompositeUuid))
                .getModificationsInfos().getFirst().getUuid();
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid, childUuid), "B", true);
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid, childUuid), "A", false);
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid), "C", true);
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.READ));

        // a tag the shared modification and its content are associated with is allowed, whatever its applicability
        mockMvc.perform(areRootNetworkTagsAllowed("containerUuids", TEST_GROUP2_ID, "A", "B")).andExpect(status().isOk());

        // C is not, the shared modification being associated with it but not its content: from the container, from the
        // reference or from the shared modification itself; only the tags the modifications lack are reported missing
        for (var request : List.of(areRootNetworkTagsAllowed("containerUuids", TEST_GROUP2_ID, "A", "C"),
                areRootNetworkTagsAllowed("modificationUuids", referenceUuid, "C"),
                areRootNetworkTagsAllowed("sharedUuids", sharedCompositeUuid, "C"))) {
            mockMvc.perform(request).andExpect(status().isForbidden())
                    .andExpect(jsonPath("$.businessErrorCode").value("modification.rootNetworkTagsForbiddenByShared"))
                    .andExpect(jsonPath("$.businessErrorValues.missingTags").value("C"))
                    .andExpect(jsonPath("$.businessErrorValues.missingTagsCount").value(1));
        }
        mockMvc.perform(areRootNetworkTagsAllowed("containerUuids", TEST_GROUP2_ID, "A", "C", "D"))
                .andExpect(status().isForbidden())
                .andExpect(jsonPath("$.businessErrorValues.missingTags").value("C, D"))
                .andExpect(jsonPath("$.businessErrorValues.missingTagsCount").value(2));

        // a user who can write on the shared modification may associate it with any tag
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.WRITE));
        mockMvc.perform(areRootNetworkTagsAllowed("containerUuids", TEST_GROUP2_ID, "C")).andExpect(status().isOk());

        // a container pointing at no shared modification does not even need the permission to be checked
        clearInvocations(directoryService);
        mockMvc.perform(areRootNetworkTagsAllowed("containerUuids", TEST_GROUP_ID, "C")).andExpect(status().isOk());
        verifyNoInteractions(directoryService);
    }

    @Test
    void testGetRootNetworkTagsNamingRestrictions() throws Exception {
        UUID sharedCompositeUuid = insertSharedCompositeInSecondGroup();
        UUID childUuid = ((CompositeModificationInfos) networkModificationRepository.getModificationInfo(sharedCompositeUuid))
                .getModificationsInfos().getFirst().getUuid();
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid, childUuid), "B", true);
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid, childUuid), "A", false);
        networkModificationRepository.updateRootNetworkApplicability(List.of(sharedCompositeUuid), "C", true);

        // the user cannot write on the shared modification: only the tags it and all its content are associated with
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.READ));
        assertEquals(new RestrictionsOnTags(true, List.of("A", "B")), getRootNetworkTagsNamingRestrictions(TEST_GROUP2_ID));
        // the tags already used are left out, as in the error values when a tag is refused
        assertEquals(new RestrictionsOnTags(true, List.of("B")), getRootNetworkTagsNamingRestrictions(TEST_GROUP2_ID, "A"));

        // a user who can write on it may use any tag
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.WRITE));
        assertEquals(RestrictionsOnTags.UNRESTRICTED, getRootNetworkTagsNamingRestrictions(TEST_GROUP2_ID));

        // a container pointing at no shared modification does not even need the permission to be checked
        clearInvocations(directoryService);
        assertEquals(RestrictionsOnTags.UNRESTRICTED, getRootNetworkTagsNamingRestrictions(TEST_GROUP_ID));
        verifyNoInteractions(directoryService);
    }

    private RestrictionsOnTags getRootNetworkTagsNamingRestrictions(UUID containerUuid, String... usedTags) throws Exception {
        return mapper.readValue(mockMvc.perform(post("/v1/containers/root-network-tags/naming-restrictions")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(mapper.writeValueAsString(new RootNetworkTagsNamingInfos(List.of(containerUuid), List.of(usedTags))))
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), RestrictionsOnTags.class);
    }

    private MockHttpServletRequestBuilder areRootNetworkTagsAllowed(String uuidsField, UUID uuid, String... tags) throws Exception {
        return post("/v1/containers/root-network-tags/authorized")
                .contentType(MediaType.APPLICATION_JSON)
                .content(mapper.writeValueAsString(Map.of(uuidsField, List.of(uuid), "tags", List.of(tags))))
                .header(HEADER_USER_ID, TEST_USER_ID);
    }

    private UUID insertSharedCompositeInSecondGroup() throws Exception {
        return insertSharedCompositeInSecondGroup(createSomeSwitchModifications(TEST_GROUP_ID, 1));
    }

    private UUID insertSharedCompositeInSecondGroup(List<ModificationInfos> content) throws Exception {
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "shared")
                        .content(mapper.writeValueAsString(content.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sharedCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        runRequestAsync(mockMvc, put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP2_ID + "?action=INSERT")
                .content(getJsonBodyModificationCompositeToBeInserted(List.of(new CompositeInfos(sharedCompositeUuid, "shared", true, null))))
                .contentType(MediaType.APPLICATION_JSON), status().isOk());
        return sharedCompositeUuid;
    }

    @Test
    void testTheReferencesTellWhetherTheirReaderMayEditThem() throws Exception {
        List<ModificationInfos> switchMods = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        MvcResult mvcResult = mockMvc.perform(post(URI_COMPOSITE_NETWORK_MODIF_BASE).queryParam("rootNetworkTags", "PH1").queryParam("name", "shared")
                        .content(mapper.writeValueAsString(switchMods.stream().map(ModificationInfos::getUuid).toList()))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        UUID sharedCompositeUuid = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        runRequestAsync(mockMvc, put(URI_COMPOSITE_NETWORK_MODIF_BASE + "/groups/" + TEST_GROUP2_ID + "?action=INSERT")
                .content(getJsonBodyModificationCompositeToBeInserted(List.of(new CompositeInfos(sharedCompositeUuid, "shared", true, null))))
                .contentType(MediaType.APPLICATION_JSON), status().isOk());
        UUID referenceUuid = networkModificationRepository.getModifications(TEST_GROUP2_ID, true).getLast().getUuid();
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.READ));

        // the container lists the reference as not editable, its reader holding no more than READ on the shared modification
        mockMvc.perform(get("/v1/containers/" + TEST_GROUP2_ID + "/network-modifications?onlyMetadata=true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$[0].editable").value(false));

        // and so does the reference read on its own, unfolded
        mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/" + referenceUuid).header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.editable").value(false));

        // a shared modification the directory knows nothing about is not editable either
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of());
        mockMvc.perform(get("/v1/containers/" + TEST_GROUP2_ID + "/network-modifications?onlyMetadata=true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$[0].editable").value(false));

        // if no user is supplied, the permissions are read for the anonymous user, who holds none
        clearInvocations(directoryService);
        mockMvc.perform(get("/v1/containers/" + TEST_GROUP2_ID + "/network-modifications?onlyMetadata=true"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$[0].editable").value(false));
        verify(directoryService).getElementsPermissions(any(), eq("anonymousUser"));
    }

    @Test
    void testTheMetadataOfAContainerHoldsTheContentOfItsCompositesAndReferences() throws Exception {
        UUID sharedCompositeUuid = modificationRepository.save(ModificationEntity.fromDTO(CompositeModificationInfos.builder().name("shared")
                .modificationsInfos(List.of(EquipmentAttributeModificationInfos.builder().equipmentId("shared switch").equipmentAttributeName("open")
                        .equipmentAttributeValue(true).equipmentType(IdentifiableType.SWITCH).stashed(false).build()))
                .stashed(false).build())).getId();
        UUID groupUuid = UUID.randomUUID();
        networkModificationRepository.saveModifications(groupUuid, List.of(ModificationEntity.fromDTO(CompositeModificationInfos.builder().name("composite")
                .modificationsInfos(List.of(ModificationReferenceInfos.builder().referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                        .referencedId(sharedCompositeUuid).stashed(false).build()))
                .stashed(false).build())));
        when(directoryService.getElementsPermissions(any(), eq(TEST_USER_ID))).thenReturn(Map.of(sharedCompositeUuid, PermissionType.WRITE));

        // the reference nested in the composite comes with the shared composite and its content, and tells it is editable
        mockMvc.perform(get("/v1/containers/" + groupUuid + "/network-modifications?onlyMetadata=true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk())
                // the reference stands for the shared composite, one level more
                .andExpect(jsonPath("$[0].sublevelCount").value(2))
                .andExpect(jsonPath("$[0].modificationsInfos[0].sublevelCount").value(1))
                .andExpect(jsonPath("$[0].modificationsInfos[0].referencedId").value(sharedCompositeUuid.toString()))
                .andExpect(jsonPath("$[0].modificationsInfos[0].editable").value(true))
                .andExpect(jsonPath("$[0].modificationsInfos[0].referencedInfos.modificationsInfos[0].equipmentId").doesNotExist())
                .andExpect(jsonPath("$[0].modificationsInfos[0].referencedInfos.modificationsInfos[0].type").value(ModificationType.EQUIPMENT_ATTRIBUTE_MODIFICATION.name()));
        verify(directoryService, times(1)).getElementsPermissions(Set.of(sharedCompositeUuid), TEST_USER_ID);
    }

    private List<ModificationInfos> getContainerModifications(UUID containerUuid, boolean onlyMetadata) throws Exception {
        return mapper.readValue(mockMvc.perform(get(URI_GET_CONTAINER_NETWORK_MODIFICATIONS, containerUuid)
                        .queryParam("onlyMetadata", String.valueOf(onlyMetadata)))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), new TypeReference<>() { });
    }

    private boolean hasReferences(UUID... containerUuids) throws Exception {
        return mapper.readValue(mockMvc.perform(get("/v1/containers/references/exists")
                        .queryParam("uuids", Arrays.stream(containerUuids).map(UUID::toString).toArray(String[]::new)))
                .andExpect(status().isOk()).andReturn().getResponse().getContentAsString(), Boolean.class);
    }
}
