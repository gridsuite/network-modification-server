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
import com.powsybl.commons.PowsyblException;
import com.powsybl.commons.report.ReportNode;
import com.powsybl.iidm.network.*;
import com.powsybl.iidm.network.extensions.BusbarSectionPositionAdder;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import com.powsybl.iidm.network.extensions.ConnectablePositionAdder;
import com.powsybl.iidm.network.extensions.GeneratorStartup;
import com.powsybl.network.store.client.NetworkStoreService;
import com.powsybl.network.store.client.PreloadingStrategy;
import com.powsybl.network.store.iidm.impl.NetworkFactoryImpl;
import com.powsybl.ws.commons.error.BaseExceptionHandler;
import org.apache.commons.collections4.ListUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.LoadCreationInfos.LoadCreationInfosBuilder;
import org.gridsuite.modification.error.NetworkModificationException;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.server.dto.*;
import org.gridsuite.modification.server.elasticsearch.EquipmentInfosRepository;
import org.gridsuite.modification.server.elasticsearch.EquipmentInfosService;
import org.gridsuite.modification.server.elasticsearch.TombstonedEquipmentInfosRepository;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.error.ModificationBusinessErrorCode;
import org.gridsuite.modification.server.error.NetworkModificationServerException;
import org.gridsuite.modification.server.impacts.AbstractBaseImpact;
import org.gridsuite.modification.server.impacts.SimpleElementImpact;
import org.gridsuite.modification.server.impacts.TestImpactUtils;
import org.gridsuite.modification.server.repositories.NetworkModificationRepository;
import org.gridsuite.modification.server.service.DirectoryService;
import org.gridsuite.modification.server.service.FilterLoaderService;
import org.gridsuite.modification.server.service.NetworkModificationService;
import org.gridsuite.modification.server.service.NotificationService;
import org.gridsuite.modification.server.service.ReportService;
import org.gridsuite.modification.server.utils.ModificationCreation;
import org.gridsuite.modification.server.utils.NetworkCreation;
import org.gridsuite.modification.server.utils.NetworkWithTeePoint;
import org.gridsuite.modification.server.utils.TestUtils;
import org.gridsuite.modification.utils.ModificationUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.mockito.Answers;
import org.mockito.Mockito;
import org.mockito.stubbing.Answer;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.webmvc.test.autoconfigure.AutoConfigureMockMvc;
import org.springframework.context.annotation.Import;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.MvcResult;
import org.springframework.test.web.servlet.ResultActions;
import org.springframework.web.client.HttpServerErrorException;

import java.time.Instant;
import java.util.*;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.assertj.core.api.Assertions.assertThat;
import static org.gridsuite.modification.ModificationType.*;
import static org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability.SIDE1;
import static org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability.SIDE2;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.BUSBAR_SECTION_NOT_FOUND;
import static org.gridsuite.modification.error.NetworkModificationExceptionType.MODIFICATION_ERROR;
import static org.gridsuite.modification.server.NetworkModificationController.HEADER_USER_ID;
import static org.gridsuite.modification.server.elasticsearch.EquipmentInfosService.getIndexedEquipmentTypes;
import static org.gridsuite.modification.server.error.ModificationBusinessErrorCode.*;
import static org.gridsuite.modification.server.impacts.TestImpactUtils.*;
import static org.gridsuite.modification.server.report.NetworkModificationServerReportResourceBundle.ERROR_MESSAGE_KEY;
import static org.gridsuite.modification.server.utils.TestUtils.assertLogMessage;
import static org.gridsuite.modification.server.utils.TestUtils.runRequestAsync;
import static org.gridsuite.modification.server.utils.assertions.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.*;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.content;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 * @author Slimane Amar <slimane.amar at rte-france.com>
 */
@AutoConfigureMockMvc
@SpringBootTest
@ContextConfigurationWithTestChannel
@Import(BaseExceptionHandler.class)
@Tag("IntegrationTest")
class ModificationControllerTest {

    private static final String TEST_USER_ID = "userId";
    private static final UUID TEST_NETWORK_ID = UUID.fromString("7928181c-7977-4592-ba19-88027e4254e4");
    private static final UUID TEST_NETWORK_ID_2 = UUID.fromString("7928181e-7977-4592-ba19-88027e4254e4");
    private static final UUID TEST_NETWORK_WITH_TEE_POINT_ID = UUID.fromString("1928181e-7974-4592-ba19-88027e4254e4");
    private static final UUID NOT_FOUND_NETWORK_ID = UUID.fromString("aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa");
    private static final UUID TEST_NETWORK_WITH_FLUSH_ERROR_ID = UUID.fromString("eeeeeeee-eeee-eeee-eeee-eeeeeeeeeeee");
    private static final UUID TEST_GROUP_ID = UUID.randomUUID();
    private static final UUID TEST_GROUP2_ID = UUID.randomUUID();
    private static final UUID TEST_GROUP3_ID = UUID.randomUUID();
    private static final UUID TEST_NETWORK_BUS_BREAKER_ID = UUID.fromString("11111111-7977-4592-ba19-88027e4254e4");
    private static final UUID TEST_NETWORK_MIXED_TOPOLOGY_ID = UUID.fromString("22222222-7977-4592-ba19-88027e4254e4");
    private static final String VARIANT_NOT_EXISTING_ID = "variant_not_existing";
    private static final UUID TEST_REPORT_ID = UUID.randomUUID();

    private static final String ROOT_NETWORK_TAG = "PH1";
    private static final String RENAMED_ROOT_NETWORK_TAG = "PH2";
    private static final String NEW_ROOT_NETWORK_TAG = "PH3";

    private static final String URI_NETWORK_MODIF_BASE = "/v1/network-modifications";
    private static final String NETWORK_MODIFICATION_URI = URI_NETWORK_MODIF_BASE + "?groupUuid=" + TEST_GROUP_ID;
    private static final String NETWORK_MODIFICATION_URI_2 = URI_NETWORK_MODIF_BASE + "?groupUuid=" + TEST_GROUP2_ID;
    private static final String NETWORK_MODIFICATION_URI_3 = URI_NETWORK_MODIF_BASE + "?groupUuid=" + TEST_GROUP3_ID;

    @Autowired
    private MockMvc mockMvc;

    @Autowired
    private ObjectMapper mapper;
    @MockitoBean
    private NetworkStoreService networkStoreService;

    @Autowired
    private NetworkModificationRepository modificationRepository;

    @MockitoBean
    private ReportService reportService;

    @MockitoBean
    private DirectoryService directoryService;

    @MockitoBean(answers = Answers.RETURNS_DEEP_STUBS)
    private FilterLoaderService filterLoaderService;

    @MockitoBean
    private NotificationService notificationService;

    @Autowired
    private NetworkModificationService networkModificationService;

    @Autowired
    private EquipmentInfosService equipmentInfosService;

    @Autowired
    private EquipmentInfosRepository equipmentInfosRepository;

    @Autowired
    private TombstonedEquipmentInfosRepository tombstonedEquipmentInfosRepository;

    private ObjectWriter objectWriter;
    private Network network;

    private Network network2;

    private Network networkWithTeePoint;
    private Network networkBusBreaker;
    @Autowired
    private ObjectMapper objectMapper;

    @BeforeEach
    void setUp() {
        objectWriter = mapper.writer().withDefaultPrettyPrinter();
        network = NetworkCreation.create(TEST_NETWORK_ID, true);
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_ID), nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> network);
        network2 = NetworkCreation.create(TEST_NETWORK_ID_2, false);
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_ID_2), nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> network2);

        networkWithTeePoint = NetworkWithTeePoint.create(TEST_NETWORK_WITH_TEE_POINT_ID);
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_WITH_TEE_POINT_ID), nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> networkWithTeePoint);

        when(networkStoreService.getNetwork(eq(NOT_FOUND_NETWORK_ID), nullable(PreloadingStrategy.class))).thenThrow(new PowsyblException());
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_WITH_FLUSH_ERROR_ID),
                nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> NetworkCreation.create(TEST_NETWORK_WITH_FLUSH_ERROR_ID, true));

        networkBusBreaker = NetworkCreation.createBusBreaker(TEST_NETWORK_BUS_BREAKER_ID);
        when(networkStoreService.getNetwork(eq(TEST_NETWORK_BUS_BREAKER_ID), nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> networkBusBreaker);

        when(networkStoreService.getNetwork(eq(TEST_NETWORK_MIXED_TOPOLOGY_ID),
                nullable(PreloadingStrategy.class))).then((Answer<Network>) invocation -> NetworkCreation.createMixedTopology(TEST_NETWORK_MIXED_TOPOLOGY_ID));
        when(networkStoreService.networkExists(any(UUID.class))).thenReturn(true);

        doThrow(new HttpServerErrorException(HttpStatus.INTERNAL_SERVER_ERROR, "Internal server error"))
            .when(networkStoreService).flush(argThat(n -> TEST_NETWORK_WITH_FLUSH_ERROR_ID.toString().equals(n.getId())));

        // clean DB
        modificationRepository.deleteAll();
        equipmentInfosService.deleteAll();
    }

    @AfterEach
    void tearOff() {
        // clean DB
        modificationRepository.deleteAll();
        equipmentInfosService.deleteAll();
    }

    private static Stream<Arguments> provideModificationInfos() {
        return Stream.of(
                Arguments.of(EquipmentAttributeModificationInfos.builder()
                        .equipmentType(IdentifiableType.SWITCH)
                        .equipmentAttributeName("open")
                        .equipmentAttributeValue(true)
                        .equipmentId("v1b1")
                        .build()
                ),
                Arguments.of(ModificationCreation.getCreationLoad(
                        "v1",
                        "idLoad",
                        "nameLoad",
                        "1.1",
                        LoadType.UNDEFINED)),
                Arguments.of(GeneratorModificationInfos.builder()
                        .equipmentId("idGenerator")
                        .targetP(new AttributeModification<>(10., OperationType.SET))
                        .build())
        );
    }

    private boolean existTombstonedEquipmentInfos(String equipmentId, UUID networkUuid, String variantId) {
        return tombstonedEquipmentInfosRepository.findAllByNetworkUuidAndVariantId(networkUuid, variantId).stream().anyMatch(t -> t.getId().equals(equipmentId));
    }

    private void assertApplicationStatusOK(MvcResult mvcResult) throws Exception {
        NetworkModificationsResult networkModificationsResult = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, networkModificationsResult.modificationResults().size());
        assertTrue(networkModificationsResult.modificationResults().getFirst().isPresent());
        assertNotEquals(NetworkModificationResult.ApplicationStatus.WITH_ERRORS, networkModificationsResult.modificationResults().getFirst().get().getApplicationStatus());
    }

    private String getErrorDetail(MvcResult mvcResult) throws Exception {
        return mapper.readTree(mvcResult.getResponse().getContentAsString()).get("detail").asText();
    }

    private String getJsonBody(List<UUID> uuids, String variantId) throws JsonProcessingException {
        return TestUtils.getJsonBody(uuids, TEST_NETWORK_ID, variantId);
    }

    private static String copyUri(UUID targetGroupUuid) {
        return "/v1/groups/" + targetGroupUuid + "/network-modifications/copy";
    }

    private static String moveUri(UUID targetGroupUuid) {
        return "/v1/groups/" + targetGroupUuid + "/network-modifications/move";
    }

    /** One move per modification, all from the origin group root list to the target group root list. */
    private static List<ModificationMoveInfos> moves(List<UUID> modificationUuids, UUID insertBeforeUuid) {
        return modificationUuids.stream().map(uuid -> new ModificationMoveInfos(uuid, null, null, insertBeforeUuid)).toList();
    }

    private String getJsonBodyMove(List<ModificationMoveInfos> moveInfos, String variantId) throws JsonProcessingException {
        return mapper.writeValueAsString(org.springframework.data.util.Pair.of(moveInfos,
                List.of(TestUtils.contextOnAnyRootNetwork(TEST_NETWORK_ID, variantId, UUID.randomUUID(), UUID.randomUUID()))));
    }

    @Test
    void testModificationException() {
        assertEquals(new NetworkModificationException(MODIFICATION_ERROR).getMessage(), MODIFICATION_ERROR.getMessage());
        assertEquals(new NetworkModificationException(MODIFICATION_ERROR, "Error message").getMessage(), MODIFICATION_ERROR.getMessage() + " : Error message");
        assertEquals(new NetworkModificationException(MODIFICATION_ERROR, new IllegalArgumentException("Error message")).getMessage(), MODIFICATION_ERROR.getMessage() + " : Error message");
    }

    @Test
    void testEquipmentIdNonNull() {
        String errorMessage = "equipmentId is marked non-null but is null";
        LoadCreationInfosBuilder<?, ?> loadCreationBuilder = LoadCreationInfos.builder();
        assertEquals(errorMessage, assertThrows(NullPointerException.class, loadCreationBuilder::build).getMessage());
        assertEquals(errorMessage, assertThrows(NullPointerException.class, () -> loadCreationBuilder.equipmentId(null)).getMessage());
        LoadCreationInfos loadCreationInfos = LoadCreationInfos.builder().equipmentId("idLoad").build();
        assertEquals(errorMessage, assertThrows(NullPointerException.class, () -> loadCreationInfos.setEquipmentId(null)).getMessage());
    }

    @Test
    void testNetworkNotFound() throws Exception {
        String body = TestUtils.getJsonBody(LoadCreationInfos.builder().equipmentId("id").build(), NOT_FOUND_NETWORK_ID, NetworkCreation.VARIANT_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc,
            post(NETWORK_MODIFICATION_URI).content(body).contentType(MediaType.APPLICATION_JSON),
            status().isNotFound());
        assertEquals(String.format(NETWORK_NOT_FOUND.messageTemplate(), NOT_FOUND_NETWORK_ID), getErrorDetail(mvcResult));
    }

    @Test
    void assertThrowsUpdateModificationNotFound() {
        UUID modificationUuid = UUID.randomUUID();
        ModificationInfos modificationInfos = LoadCreationInfos.builder().equipmentId("id").build();
        ModificationBusinessErrorCode businessErrorCode = assertThrows(NetworkModificationServerException.class,
            () -> networkModificationService.updateNetworkModification(modificationUuid, modificationInfos, TEST_USER_ID)).getBusinessErrorCode();
        assertEquals(ModificationBusinessErrorCode.MODIFICATION_NOT_FOUND, businessErrorCode);
        assertThrows(NullPointerException.class, () -> networkModificationService.updateNetworkModification(modificationUuid, null, TEST_USER_ID));
    }

    @Test
    void testNetworkModificationsToExport() throws Exception {
        MvcResult mvcResult;
        String resultAsString;

        // Create two equipment modifications (exportable)
        EquipmentAttributeModificationInfos switchStatusModification = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();

        String switchJson = TestUtils.getJsonBody(switchStatusModification, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        //creating modifications associated to default group
        mvcResult = runRequestAsync(mockMvc,
                post(NETWORK_MODIFICATION_URI)
                        .content(switchJson)
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        assertApplicationStatusOK(mvcResult);

        EquipmentAttributeModificationInfos loadModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .stashed(true)
                .equipmentAttributeName("v1load")
                .equipmentId("v1load")
                .build();
        String loadModificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(loadModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        // Create a non-exportable modification
        ByFormulaModificationInfos byFormulaModificationInfos = ByFormulaModificationInfos.builder()
                .formulaInfosList(List.of())
                .identifiableType(IdentifiableType.VOLTAGE_LEVEL)
                .build();

        String customJson = TestUtils.getJsonBody(byFormulaModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        runRequestAsync(mockMvc,
                post(NETWORK_MODIFICATION_URI)
                        .content(customJson)
                        .contentType(MediaType.APPLICATION_JSON),
                status().isOk());

        // check group existance
        List<UUID> groupUuids = networkModificationService.getModificationGroups();
        assertEquals(groupUuids, List.of(TEST_GROUP_ID));

        // get export modifications Infos group
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/export", TEST_GROUP_ID))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        NetworkModificationExportInfos exportInfos = mapper.readValue(resultAsString, NetworkModificationExportInfos.class);

        assertEquals(1, exportInfos.exportedModifications().size());
        assertEquals(1, exportInfos.unexportedModifications().size());
        assertEquals(exportInfos.unexportedModifications().getFirst().type(), byFormulaModificationInfos.getType());

        // delete group
        mockMvc.perform(delete("/v1/groups/{groupUuid}", TEST_GROUP_ID).header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // Export after deletion should return empty lists
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/export", TEST_GROUP_ID))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        exportInfos = mapper.readValue(resultAsString, NetworkModificationExportInfos.class);
        assertEquals(exportInfos.exportedModifications(), List.of());
        assertEquals(exportInfos.unexportedModifications(), List.of());
    }

    @Test
    void testModificationGroups() throws Exception {
        MvcResult mvcResult;
        String resultAsString;

        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        String switchStatusModificationInfosJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);

        // no groups
        List<UUID> bsicListResult = networkModificationService.getModificationGroups();
        assertEquals(bsicListResult, List.of());
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(switchStatusModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        // switch opening to create the default group
        List<UUID> bsicListResultUUID = networkModificationService.getModificationGroups();
        assertEquals(bsicListResultUUID, List.of(TEST_GROUP_ID));
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications", TEST_GROUP_ID)).andExpectAll(
         status().isOk(),
         content().contentType(MediaType.APPLICATION_JSON))
         .andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        List<ModificationInfos> bsicListResulModifInfos = mapper.readValue(resultAsString, new TypeReference<>() { });
        assertEquals(1, bsicListResulModifInfos.size());
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", TEST_GROUP_ID))
                        .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                        .andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        List<ModificationInfos> bsicListResultInfos = mapper.readValue(resultAsString, new TypeReference<>() { });
        assertEquals(1, bsicListResultInfos.size());

        // delete the default modification group of a network
        mockMvc.perform(delete("/v1/groups/{groupUuid}", TEST_GROUP_ID).header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", TEST_GROUP_ID)).andExpectAll(
         status().isOk(),
         content().contentType(MediaType.APPLICATION_JSON))
         .andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        List<ModificationInfos> bsicListModificationInfos = mapper.readValue(resultAsString, new TypeReference<>() { });
        assertEquals(bsicListModificationInfos, List.of());
    }

    @Test
    void testRestoreNetworkModifications() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        String switchStatusModificationInfosJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(switchStatusModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL);
        assertEquals(1, modifications.size());

        String uuidString = modifications.getFirst().getUuid().toString();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED).size());

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "false")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals(0, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED).size());
    }

    @Test
    void testStashNetworkModifications() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        String switchStatusModificationInfosJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(switchStatusModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(1, modifications.size());
        String uuidString = modifications.getFirst().getUuid().toString();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals(true, modificationRepository.getModificationInfo(UUID.fromString(uuidString)).getStashed());

        // modification references are not stashed but deleted, those nested in a stashed composite included
        UUID sharedUuid = modificationRepository.saveModifications(TEST_GROUP2_ID,
                List.of(ModificationEntity.fromDTO(compositeOf(List.of(switchStatusModificationInfos))))).getFirst().getUuid();
        List<ModificationInfos> saved = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(
                ModificationEntity.fromDTO(referenceTo(sharedUuid)),
                ModificationEntity.fromDTO(compositeOf(List.of(referenceTo(sharedUuid), switchStatusModificationInfos)))));
        UUID rootReferenceUuid = saved.get(0).getUuid();
        UUID compositeUuid = saved.get(1).getUuid();
        UUID nestedReferenceUuid = ((CompositeModificationInfos) saved.get(1)).getModificationsInfos().getFirst().getUuid();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", rootReferenceUuid.toString(), compositeUuid.toString())
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        List<UUID> referenceUuids = List.of(rootReferenceUuid, nestedReferenceUuid);
        verify(notificationService).emitSharingLinksChanged(eq(SharingLinkAction.DELETE), eq(TEST_GROUP_ID), argThat(references -> references.size() == 2
                && references.stream().map(ModificationReferenceData::modificationUuid).toList().containsAll(referenceUuids)), eq(TEST_USER_ID));
        // the composite goes to the trash without its reference
        CompositeModificationInfos stashedComposite = (CompositeModificationInfos) modificationRepository.getModificationInfo(compositeUuid);
        assertTrue(stashedComposite.getStashed());
        assertEquals(1, stashedComposite.getModificationsInfos().size());
    }

    @Test
    void testDeleteModificationReferencesOfAGroup() throws Exception {
        UUID sharedUuid = modificationRepository.saveModifications(TEST_GROUP2_ID,
                List.of(ModificationEntity.fromDTO(compositeOf(List.of(LoadModificationInfos.builder().equipmentId("v1load").build()))))).getFirst().getUuid();
        // reference ; plain ; composite ── reference
        List<ModificationInfos> saved = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(
                ModificationEntity.fromDTO(referenceTo(sharedUuid)),
                ModificationEntity.fromDTO(LoadModificationInfos.builder().equipmentId("v1load").build()),
                ModificationEntity.fromDTO(compositeOf(List.of(referenceTo(sharedUuid))))));
        List<UUID> referenceUuids = List.of(saved.get(0).getUuid(), ((CompositeModificationInfos) saved.get(2)).getModificationsInfos().getFirst().getUuid());

        mockMvc.perform(delete("/v1/groups/{groupUuid}/references", TEST_GROUP_ID)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // the references, those nested in a composite included, are deleted and unlinked from their shared composite
        verify(notificationService).emitSharingLinksChanged(eq(SharingLinkAction.DELETE), eq(TEST_GROUP_ID), argThat(references -> references.size() == 2
                && references.stream().map(ModificationReferenceData::modificationUuid).toList().containsAll(referenceUuids)), eq(TEST_USER_ID));
        assertEquals(List.of(saved.get(1).getUuid(), saved.get(2).getUuid()),
                modificationRepository.getModifications(TEST_GROUP_ID, true).stream().map(ModificationInfos::getUuid).toList());
    }

    @Test
    void testDisableNetworkModifications() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
            .equipmentType(IdentifiableType.SWITCH)
            .equipmentAttributeName("open")
            .equipmentAttributeValue(true)
            .equipmentId("v1b1")
            .stashed(false)
            .activated(true)
            .build();
        String switchStatusModificationInfosJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(switchStatusModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(1, modifications.size());
        assertEquals(true, modifications.getFirst().getActivated());

        String uuidString = modifications.getFirst().getUuid().toString();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/activation")
                .content(mapper.writeValueAsString(List.of(uuidString)))
                .contentType(MediaType.APPLICATION_JSON)
                .queryParam("active", "false")
                .header(HEADER_USER_ID, TEST_USER_ID)
        ).andExpect(status().isOk());
        assertEquals(false, modificationRepository.getModifications(TEST_GROUP_ID, true).getFirst().getActivated());
    }

    @Test
    void testUpdateRootNetworkApplicability() throws Exception {
        List<ModificationInfos> modifications = createSomeSwitchModifications(TEST_GROUP_ID, 2);
        UUID deactivatedUuid = modifications.get(0).getUuid();
        UUID untouchedUuid = modifications.get(1).getUuid();

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/root-network-applicability")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(mapper.writeValueAsString(List.of(deactivatedUuid)))
                .contentType(MediaType.APPLICATION_JSON)
                .queryParam("rootNetworkTag", ROOT_NETWORK_TAG)
                .queryParam("applicable", "false")
        ).andExpect(status().isOk());

        Map<UUID, Map<String, Boolean>> applicabilities = readApplicabilities(TEST_GROUP_ID);

        assertEquals(Map.of(ROOT_NETWORK_TAG, false), applicabilities.get(deactivatedUuid),
                "The applicability comes with the modifications themselves, no separate fetch needed");
        assertEquals(Map.of(), applicabilities.get(untouchedUuid));
    }

    private Map<UUID, Map<String, Boolean>> readApplicabilities(UUID groupUuid) throws Exception {
        MvcResult mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", groupUuid))
                .andExpect(status().isOk())
                .andReturn();
        List<ModificationInfos> metadata = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        return metadata.stream()
                .collect(Collectors.toMap(ModificationInfos::getUuid, ModificationInfos::getApplicabilityByRootNetworkTag));
    }

    @Test
    void testAddRenameAndDeleteRootNetworkTag() throws Exception {
        List<ModificationInfos> modifications = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID modificationUuid = modifications.getFirst().getUuid();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/root-network-applicability")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(mapper.writeValueAsString(List.of(modificationUuid)))
                .contentType(MediaType.APPLICATION_JSON)
                .queryParam("rootNetworkTag", ROOT_NETWORK_TAG)
                .queryParam("applicable", "false")
        ).andExpect(status().isOk());

        mockMvc.perform(post(URI_NETWORK_MODIF_BASE + "/root-network-tag")
                .queryParam("groupUuids", TEST_GROUP_ID.toString())
                .queryParam("newTag", NEW_ROOT_NETWORK_TAG)
        ).andExpect(status().isOk());
        assertEquals(Map.of(ROOT_NETWORK_TAG, false, NEW_ROOT_NETWORK_TAG, false), readApplicabilities(TEST_GROUP_ID).get(modificationUuid));

        // renaming the root network tag carries along its applicabilities
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/root-network-tag")
                .queryParam("groupUuids", TEST_GROUP_ID.toString())
                .queryParam("oldTag", ROOT_NETWORK_TAG)
                .queryParam("newTag", RENAMED_ROOT_NETWORK_TAG)
                .header(HEADER_USER_ID, TEST_USER_ID)
        ).andExpect(status().isOk());
        assertEquals(Map.of(RENAMED_ROOT_NETWORK_TAG, false, NEW_ROOT_NETWORK_TAG, false), readApplicabilities(TEST_GROUP_ID).get(modificationUuid));

        // and dropping the tag takes its applicabilities away
        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE + "/root-network-tag")
                .queryParam("groupUuids", TEST_GROUP_ID.toString())
                .queryParam("rootNetworkTags", RENAMED_ROOT_NETWORK_TAG)
        ).andExpect(status().isOk());
        assertEquals(Map.of(NEW_ROOT_NETWORK_TAG, false), readApplicabilities(TEST_GROUP_ID).get(modificationUuid));
    }

    @Test
    void testWrittenModificationsAreAssociatedWithTheRootNetworks() throws Exception {
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH).equipmentAttributeName("open").equipmentAttributeValue(true).equipmentId("v1b1").build();
        String bodyJson = mapper.writeValueAsString(org.springframework.data.util.Pair.of(switchStatusModificationInfos,
                List.of(new ModificationApplicationContext(TEST_NETWORK_ID, NetworkCreation.VARIANT_ID, UUID.randomUUID(), UUID.randomUUID(), ROOT_NETWORK_TAG))));
        MvcResult mvcResult = runRequestAsync(mockMvc, post(URI_NETWORK_MODIF_BASE + "?groupUuid=" + TEST_GROUP_ID).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        UUID modificationUuid = modificationRepository.getModifications(TEST_GROUP_ID, true).getFirst().getUuid();
        assertEquals(Map.of(ROOT_NETWORK_TAG, true), readApplicabilities(TEST_GROUP_ID).get(modificationUuid),
                "A modification is associated with the root networks it is applied on as it is written");

        // a copy of the group, maybe into another study, is associated with the root networks of the copy, and only with them
        UUID newGroupUuid = UUID.randomUUID();
        mockMvc.perform(post("/v1/groups/" + TEST_GROUP_ID + "/duplicate")
                .queryParam("groupUuid", newGroupUuid.toString())
                .queryParam("nodeContainerUuid", UUID.randomUUID().toString())
                .queryParam("studyRootContainerUuid", UUID.randomUUID().toString())
                .queryParam("rootNetworkTags", RENAMED_ROOT_NETWORK_TAG)
                .header(HEADER_USER_ID, TEST_USER_ID)
        ).andExpect(status().isOk());
        assertEquals(List.of(Map.of(RENAMED_ROOT_NETWORK_TAG, true)), List.copyOf(readApplicabilities(newGroupUuid).values()));
    }

    @Test
    void testUpdateRootNetworkApplicabilityWithTooLongTag() throws Exception {
        List<ModificationInfos> modifications = createSomeSwitchModifications(TEST_GROUP_ID, 1);

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/root-network-applicability")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(mapper.writeValueAsString(List.of(modifications.getFirst().getUuid())))
                .contentType(MediaType.APPLICATION_JSON)
                .queryParam("rootNetworkTag", "TOO_LONG")
                .queryParam("applicable", "false")
        ).andExpect(status().isBadRequest())
            .andExpect(jsonPath("$.businessErrorCode").value(ROOT_NETWORK_TAG_TOO_LONG.value()))
            .andExpect(jsonPath("$.businessErrorValues.maxLength").value(ModificationEntity.ROOT_NETWORK_TAG_MAX_LENGTH));
    }

    @Test
    void testUpdateModificationDescription() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
            .equipmentType(IdentifiableType.SWITCH)
            .equipmentAttributeName("open")
            .equipmentAttributeValue(true)
            .equipmentId("v1b1")
            .stashed(false)
            .description("old description")
            .build();
        String updateModificationDescriptionJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(updateModificationDescriptionJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(1, modifications.size());
        assertEquals("old description", modifications.getFirst().getDescription());

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/" + modifications.getFirst().getUuid().toString() + "/name-and-description")
                        .queryParam(HEADER_USER_ID, "userId")
                        .content(mapper.writeValueAsString(ModificationMetadata.builder().description("new description").build()))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID)
                ).andExpect(status().isOk());

        assertEquals("new description", modificationRepository.getModifications(TEST_GROUP_ID, true).getFirst().getDescription());
    }

    @Test
    void testUpdateModificationActivation() {
        // create a composite modification and set all its metadata fields
        UUID compositeUuid = modificationRepository.createCompositeModificationByCopying("", List.of(), List.of(), null);
        assertEquals(true, modificationRepository.getModificationInfo(compositeUuid).getActivated());

        // update activation
        modificationRepository.updateModificationActivation(List.of(compositeUuid), false);
        assertEquals(false, modificationRepository.getModificationInfo(compositeUuid).getActivated());
        modificationRepository.updateModificationActivation(List.of(compositeUuid), true);
        assertEquals(true, modificationRepository.getModificationInfo(compositeUuid).getActivated());
    }

    @Test
    void testDeleteModification() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos switchStatusModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        String switchStatusModificationInfosJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(switchStatusModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testElementModificationImpact(mapper, mvcResult.getResponse().getContentAsString(), Set.of("s1"));

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(1, modifications.size());
        String uuidString = modifications.getFirst().getUuid().toString();
        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE)
                        .queryParam("uuids", uuidString)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        assertEquals(0, modificationRepository.getModifications(TEST_GROUP_ID, false).size());

        // deleting a modification that no longer exists does nothing
        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE)
                        .queryParam("uuids", uuidString)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        mockMvc.perform(delete("/v1/groups/" + TEST_GROUP_ID).header(HEADER_USER_ID, TEST_USER_ID)).andExpect(status().isOk());
        // deleting a group that no longer exists does nothing
        mockMvc.perform(delete("/v1/groups/" + TEST_GROUP_ID).header(HEADER_USER_ID, TEST_USER_ID)).andExpect(status().isOk());

        // a shared composite, and another one holding a reference to it
        UUID sharedUuid = modificationRepository.saveModifications(TEST_GROUP2_ID,
                List.of(ModificationEntity.fromDTO(compositeOf(List.of(switchStatusModificationInfos))))).getFirst().getUuid();
        CompositeModificationInfos otherShared = (CompositeModificationInfos) modificationRepository.saveModifications(TEST_GROUP2_ID,
                List.of(ModificationEntity.fromDTO(compositeOf(List.of(referenceTo(sharedUuid)))))).getFirst();
        UUID referenceInOtherSharedUuid = otherShared.getModificationsInfos().getFirst().getUuid();
        // reference ; composite ── (reference, leaf) ; reference to the other shared composite
        List<ModificationInfos> saved = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(
                ModificationEntity.fromDTO(referenceTo(sharedUuid)),
                ModificationEntity.fromDTO(compositeOf(List.of(referenceTo(sharedUuid), switchStatusModificationInfos))),
                ModificationEntity.fromDTO(referenceTo(otherShared.getUuid()))));
        UUID rootReferenceUuid = saved.get(0).getUuid();
        List<ModificationInfos> compositeContent = ((CompositeModificationInfos) saved.get(1)).getModificationsInfos();
        UUID referenceToOtherSharedUuid = saved.get(2).getUuid();
        String savedUuids = String.join(",", saved.stream().map(modification -> modification.getUuid().toString()).toList());

        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE)
                        .queryParam("uuids", savedUuids)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        // the content of the deleted composite goes with it, and its reference is unlinked too
        compositeContent.stream().map(ModificationInfos::getUuid).forEach(uuid -> assertThrows(NetworkModificationServerException.class,
                () -> modificationRepository.getModificationInfo(uuid)));
        List<UUID> referenceUuids = List.of(rootReferenceUuid, compositeContent.getFirst().getUuid(), referenceToOtherSharedUuid);
        verify(notificationService).emitSharingLinksChanged(eq(SharingLinkAction.DELETE), eq(TEST_GROUP_ID), argThat(references -> references.size() == 3
                && references.stream().map(ModificationReferenceData::modificationUuid).toList().containsAll(referenceUuids)), eq(TEST_USER_ID));
        // the content of a referenced shared composite is not touched
        assertDoesNotThrow(() -> modificationRepository.getModificationInfo(referenceInOtherSharedUuid));
    }

    private static ModificationReferenceInfos referenceTo(UUID sharedCompositeUuid) {
        return ModificationReferenceInfos.builder()
                .referencedId(sharedCompositeUuid)
                .referenceType(ModificationReferenceInfos.Type.COMPOSITE)
                .build();
    }

    private static CompositeModificationInfos compositeOf(List<ModificationInfos> content) {
        return CompositeModificationInfos.builder()
                .uuid(UUID.randomUUID())
                .modificationsInfos(content)
                .build();
    }

    @Test
    void testDeleteModificationMissingParamError() throws Exception {
        mockMvc.perform(delete(URI_NETWORK_MODIF_BASE))
                .andExpect(status().isBadRequest());
    }

    @Test
    void testNetworkModificationsWithErrorOnNetworkFlush() throws Exception {

        GeneratorModificationInfos generatorModificationInfos = GeneratorModificationInfos.builder()
                .equipmentId("idGenerator")
                .targetP(new AttributeModification<>(10., OperationType.SET))
                .build();
        String generatorModificationInfosJson = TestUtils.getJsonBody(generatorModificationInfos, TEST_NETWORK_WITH_FLUSH_ERROR_ID, NetworkCreation.VARIANT_ID);
        runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().is5xxServerError());

        assertEquals(1, modificationRepository.getModifications(TEST_GROUP_ID, true).size());
    }

    @Test
    void testModificationWithError() throws Exception {
        GeneratorModificationInfos generatorModificationInfos = GeneratorModificationInfos.builder()
                .equipmentId("idGenerator")
                .targetP(new AttributeModification<>(20., OperationType.SET))
                .build();
        String generatorModificationInfosJson = TestUtils.getJsonBody(generatorModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP_ID, true).size());

        // apply a modification to a generator that does not exist
        generatorModificationInfos.setEquipmentId("unfound_generator");
        generatorModificationInfos.setTargetP(new AttributeModification<>(30., OperationType.SET));
        generatorModificationInfosJson = TestUtils.getJsonBody(generatorModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mockMvc.perform(post(NETWORK_MODIFICATION_URI).content(generatorModificationInfosJson).contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        assertNotNull(network.getGenerator("idGenerator"));
        assertEquals(20, network.getGenerator("idGenerator").getTargetP(), 0.1);
        assertLogMessage("The generator could not be found : Generator unfound_generator does not exist in network",
                ERROR_MESSAGE_KEY, reportService);

        assertEquals(2, modificationRepository.getModifications(TEST_GROUP_ID, true).size());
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
            String bodyJson = TestUtils.getJsonBody(switchStatusModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
            mvcResult = runRequestAsync(mockMvc, post(URI_NETWORK_MODIF_BASE + "?groupUuid=" + groupId).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
            assertApplicationStatusOK(mvcResult);
        }
        var modificationList = modificationRepository.getModifications(groupId, false);
        assertEquals(number, modificationList.size());
        return modificationList;
    }

    private ModificationInfos createDeletionModification(UUID groupId, IdentifiableType equipmentType, String equipmentName) throws Exception {
        EquipmentDeletionInfos equipmentDeletionInfos = EquipmentDeletionInfos.builder()
                .equipmentType(equipmentType)
                .equipmentId(equipmentName)
                .build();
        String bodyJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(URI_NETWORK_MODIF_BASE + "?groupUuid=" + groupId).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        var modificationList = modificationRepository.getModifications(groupId, true);
        assertFalse(modificationList.isEmpty());
        return modificationList.get(modificationList.size() - 1);
    }

    @Test
    void testCopyModification() throws Exception {
        // create 3 modifications
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 3);
        List<UUID> modificationUuidList = modificationList.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // Duplicate [0] and [1], and append them at the end of the group modification list.
        List<UUID> duplicateModificationUuidList = new ArrayList<>(modificationUuidList.subList(0, 2));
        List<UUID> badModificationUuidList = List.of(UUID.randomUUID(), UUID.randomUUID());
        duplicateModificationUuidList.addAll(badModificationUuidList);

        String bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);

        MvcResult mvcResult = runRequestAsync(mockMvc, put(copyUri(TEST_GROUP_ID)).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        var newModificationList = modificationRepository.getModifications(TEST_GROUP_ID, false);
        List<UUID> newModificationUuidList = newModificationList.stream().map(ModificationInfos::getUuid).toList();
        // now 5 modifications: first 0-1-2 are still the same, last 3-4 are new (duplicates of 0-1)
        assertEquals(5, newModificationList.size());
        assertEquals(modificationUuidList, newModificationUuidList.subList(0, 3));
        // compare duplicates 0 and 3 (same data except uuid)
        assertThat(newModificationList.get(3)).recursivelyEquals(modificationList.get(0));

        // compare duplicates 1 and 4 (same data except uuid)
        assertThat(newModificationList.get(4)).recursivelyEquals(modificationList.get(1));

        // create 1 modification in another group
        UUID otherGroupId = UUID.randomUUID();
        List<ModificationInfos> modificationListOtherGroup = createSomeSwitchModifications(otherGroupId, 1);
        List<UUID> modificationUuidListOtherGroup = modificationListOtherGroup.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // Duplicate the same modifications, and append them at the end of this new group modification list.
        duplicateModificationUuidList = new ArrayList<>(modificationUuidList.subList(0, 2));
        bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, put(copyUri(otherGroupId)).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        var newModificationListOtherGroup = modificationRepository.getModifications(otherGroupId, false);
        List<UUID> newModificationUuidListOtherGroup = newModificationListOtherGroup.stream().map(ModificationInfos::getUuid).toList();
        // now 3 modifications in new group: first 0 is still the same, last 1-2 are new (duplicates of 0-1 from first group)
        assertEquals(3, newModificationListOtherGroup.size());
        assertEquals(modificationUuidListOtherGroup, newModificationUuidListOtherGroup.subList(0, 1));
        // compare duplicates
        assertThat(newModificationListOtherGroup.get(1)).recursivelyEquals(modificationList.get(0));
        assertThat(newModificationListOtherGroup.get(2)).recursivelyEquals(modificationList.get(1));

        // Duplicate all modifications in TEST_GROUP_ID, and append them at the end of otherGroupId
        bodyJson = getJsonBody(List.of(), NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, put(copyUri(otherGroupId) + "?sourceContainerUuid=" + TEST_GROUP_ID).content(bodyJson).contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        assertApplicationStatusOK(mvcResult);

        newModificationListOtherGroup = modificationRepository.getModifications(otherGroupId, true);
        // now 8 modifications in new group: first 3 are still the same, 5 last are new duplicates from first group
        assertEquals(8, newModificationListOtherGroup.size());

        // compare duplicates
        modificationList = modificationRepository.getModifications(TEST_GROUP_ID, true);
        for (int i = 3; i < 8; ++i) {
            assertThat(newModificationListOtherGroup.get(i)).recursivelyEquals(modificationList.get(i - 3));
        }

        // Duplicate modifications from a group and from a list : illegal operation
        bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);
        mockMvc.perform(
                        put(copyUri(otherGroupId) + "?sourceContainerUuid=" + TEST_GROUP_ID)
                    .content(bodyJson)
                    .contentType(MediaType.APPLICATION_JSON)
                    .header(HEADER_USER_ID, TEST_USER_ID))
            .andExpect(status().isBadRequest())
                .andExpect(result -> assertInstanceOf(NetworkModificationServerException.class, result.getResolvedException()))
                .andExpect(result -> assertEquals(MODIFICATION_DUPLICATION_ARGUMENT_ERROR.messageTemplate(),
                        result.getResolvedException().getMessage()));
    }

    /**
     * TODO : Remove this test after the final integration of root networks
     * Need to use tne new test with modificationContextInfos DTO (see above)
     */
    @Test
    void testCopyModificationOld() throws Exception {
        // create 3 modifications
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 3);
        List<UUID> modificationUuidList = modificationList.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // Duplicate [0] and [1], and append them at the end of the group modification list.
        List<UUID> duplicateModificationUuidList = new ArrayList<>(modificationUuidList.subList(0, 2));
        List<UUID> badModificationUuidList = List.of(UUID.randomUUID(), UUID.randomUUID());
        duplicateModificationUuidList.addAll(badModificationUuidList);
        String bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);
        String url = copyUri(TEST_GROUP_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc, put(url).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        var newModificationList = modificationRepository.getModifications(TEST_GROUP_ID, false);
        List<UUID> newModificationUuidList = newModificationList.stream().map(ModificationInfos::getUuid).toList();
        // now 5 modifications: first 0-1-2 are still the same, last 3-4 are new (duplicates of 0-1)
        assertEquals(5, newModificationList.size());
        assertEquals(modificationUuidList, newModificationUuidList.subList(0, 3));
        // compare duplicates 0 and 3 (same data except uuid)
        assertThat(newModificationList.get(3)).recursivelyEquals(modificationList.get(0));

        // compare duplicates 1 and 4 (same data except uuid)
        assertThat(newModificationList.get(4)).recursivelyEquals(modificationList.get(1));

        // create 1 modification in another group
        UUID otherGroupId = UUID.randomUUID();
        List<ModificationInfos> modificationListOtherGroup = createSomeSwitchModifications(otherGroupId, 1);
        List<UUID> modificationUuidListOtherGroup = modificationListOtherGroup.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // Duplicate the same modifications, and append them at the end of this new group modification list.
        duplicateModificationUuidList = new ArrayList<>(modificationUuidList.subList(0, 2));
        String copyUrl = copyUri(otherGroupId);
        bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, put(copyUrl).content(bodyJson).contentType(MediaType.APPLICATION_JSON).header(HEADER_USER_ID, TEST_USER_ID), status().isOk());
        assertApplicationStatusOK(mvcResult);

        var newModificationListOtherGroup = modificationRepository.getModifications(otherGroupId, false);
        List<UUID> newModificationUuidListOtherGroup = newModificationListOtherGroup.stream().map(ModificationInfos::getUuid).toList();
        // now 3 modifications in new group: first 0 is still the same, last 1-2 are new (duplicates of 0-1 from first group)
        assertEquals(3, newModificationListOtherGroup.size());
        assertEquals(modificationUuidListOtherGroup, newModificationUuidListOtherGroup.subList(0, 1));
        // compare duplicates
        assertThat(newModificationListOtherGroup.get(1)).recursivelyEquals(modificationList.get(0));
        assertThat(newModificationListOtherGroup.get(2)).recursivelyEquals(modificationList.get(1));

        // Duplicate all modifications in TEST_GROUP_ID, and append them at the end of otherGroupId
        String bodyJson2 = getJsonBody(List.of(), NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, put(copyUri(otherGroupId) + "?sourceContainerUuid=" + TEST_GROUP_ID).content(bodyJson2).contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        assertApplicationStatusOK(mvcResult);

        newModificationListOtherGroup = modificationRepository.getModifications(otherGroupId, true);
        // now 8 modifications in new group: first 3 are still the same, 5 last are new duplicates from first group
        assertEquals(8, newModificationListOtherGroup.size());

        // compare duplicates
        modificationList = modificationRepository.getModifications(TEST_GROUP_ID, true);
        for (int i = 3; i < 8; ++i) {
            assertThat(newModificationListOtherGroup.get(i)).recursivelyEquals(modificationList.get(i - 3));
        }
    }

    @Test
    void testCopyModificationWithUnexistingId() throws Exception {
        // create 1 modifications
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        List<UUID> modificationUuidList = modificationList.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // Try to copy an unexisting Modification
        List<UUID> duplicateModificationUuidList = List.of(UUID.randomUUID());
        String bodyJson = getJsonBody(duplicateModificationUuidList, NetworkCreation.VARIANT_ID);
        String url = copyUri(TEST_GROUP_ID);
        mockMvc.perform(put(url).content(bodyJson)
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        var newModificationList = modificationRepository.getModifications(TEST_GROUP_ID, true);
        List<UUID> newModificationUuidList = newModificationList.stream().map(ModificationInfos::getUuid).toList();
        // we still have the same and only modification
        assertEquals(newModificationUuidList, modificationUuidList);
    }

    @Test
    void testCopyModificationReference() throws Exception {
        // Create 1 modification reference
        ModificationInfos loadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED);
        loadModificationInfo = modificationRepository.saveModifications(UUID.randomUUID(), List.of(ModificationEntity.fromDTO(loadModificationInfo))).getFirst();
        ModificationInfos modificationReferenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
            .referencedId(loadModificationInfo.getUuid())
            .referencedInfos(loadModificationInfo)
            .stashed(false)
            .build();
        modificationReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(modificationReferenceInfo))).getFirst();

        // Duplicate
        UUID otherGroupId = UUID.randomUUID();
        String bodyJson = getJsonBody(List.of(modificationReferenceInfo.getUuid()), NetworkCreation.VARIANT_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc, put(copyUri(otherGroupId)).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        // Check duplication
        List<ModificationInfos> originalReference = modificationRepository.getModifications(TEST_GROUP_ID, true);
        List<ModificationInfos> duplicateReference = modificationRepository.getModifications(otherGroupId, true);
        assertEquals(1, originalReference.size());
        assertEquals(1, duplicateReference.size());

        assertThat(originalReference.get(0)).recursivelyEquals(duplicateReference.get(0));
    }

    @Test
    void testCreateNetworkReduction() throws Exception {
        network = NetworkCreation.createForDeleteVoltageLevelOnLine(TEST_NETWORK_ID);
        UUID filterId1 = UUID.randomUUID();
        UUID filterId2 = UUID.randomUUID();
        var loadedFilters = filterLoaderService.getLoader().load(List.of(filterId1, filterId2));
        when(loadedFilters.get(filterId1).evaluate(eq(network), any(ReportNode.class))).thenReturn(List.of(network.getVoltageLevel("v2")));
        when(loadedFilters.get(filterId2).evaluate(eq(network), any(ReportNode.class))).thenReturn(List.of(network.getVoltageLevel("v3")));

        NetworkReductionInfos networkReductionInfos = NetworkReductionInfos.builder()
                .filters(List.of(new FilterInfos(filterId1, "filter1"), new FilterInfos(filterId2, "filter2")))
                .build();
        String networkReductionInfosJson = TestUtils.getJsonBody(networkReductionInfos, TEST_NETWORK_ID, null);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(networkReductionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, false);
        assertEquals(1, modifications.size());
        assertEquals(NETWORK_REDUCTION, modifications.getFirst().getType());
        NetworkReductionInfos savedNetworkReductionInfos = assertInstanceOf(NetworkReductionInfos.class, modifications.getFirst());
        assertEquals(networkReductionInfos.getFilters().stream().map(FilterInfos::getId).toList(),
                savedNetworkReductionInfos.getFilters().stream().map(FilterInfos::getId).toList());

        // Update the existing modification and check that its attributes are persisted.
        networkReductionInfos.setFilters(List.of(new FilterInfos(filterId2, "filter2")));
        networkReductionInfos.setDescription("Updated network reduction");
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE + "/{uuid}", savedNetworkReductionInfos.getUuid())
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .content(mapper.writeValueAsString(networkReductionInfos))
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        NetworkReductionInfos updatedNetworkReductionInfos = assertInstanceOf(NetworkReductionInfos.class,
                modificationRepository.getModificationInfo(savedNetworkReductionInfos.getUuid()));
        assertEquals(List.of(filterId2), updatedNetworkReductionInfos.getFilters().stream().map(FilterInfos::getId).toList());
        assertEquals(networkReductionInfos.getDescription(), updatedNetworkReductionInfos.getDescription());
    }

    @Test
    void testCreateGeneratorWithStartup() throws Exception {
        // create and build generator without startup
        GeneratorCreationInfos generatorCreationInfos = ModificationCreation.getCreationGenerator("v2", "idGenerator1", "nameGenerator1", "1B", "v2load", "LOAD", "v1");
        String generatorCreationInfosJson = TestUtils.getJsonBody(generatorCreationInfos, TEST_NETWORK_ID, null);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        GeneratorStartup generatorStartup = network.getGenerator("idGenerator1").getExtension(GeneratorStartup.class);
        assertNull(generatorStartup);

        // same for bus breaker
        GeneratorCreationInfos generatorCreationInfosBusBreaker = ModificationCreation.getCreationGenerator("v1", "idGenerator2", "nameGenerator2", "bus1", "idGenerator1", "GENERATOR", "v1");
        generatorCreationInfosJson = TestUtils.getJsonBody(generatorCreationInfosBusBreaker, TEST_NETWORK_BUS_BREAKER_ID, null);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        generatorStartup = networkStoreService.getNetwork(TEST_NETWORK_BUS_BREAKER_ID, null).getGenerator("idGenerator2").getExtension(GeneratorStartup.class);
        assertNull(generatorStartup);

        // create and build generator with startup
        generatorCreationInfos.setEquipmentId("idGenerator21");
        generatorCreationInfos.setMarginalCost(8.);
        generatorCreationInfosJson = TestUtils.getJsonBody(generatorCreationInfos, TEST_NETWORK_ID, null);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());

        assertApplicationStatusOK(mvcResult);
        generatorStartup = network.getGenerator("idGenerator21").getExtension(GeneratorStartup.class);
        assertNotNull(generatorStartup);
        assertEquals(Double.NaN, generatorStartup.getPlannedActivePowerSetpoint(), 0);
        assertEquals(8., generatorStartup.getMarginalCost(), 0);
        assertEquals(Double.NaN, generatorStartup.getPlannedOutageRate(), 0);
        assertEquals(Double.NaN, generatorStartup.getForcedOutageRate(), 0);

        // same for bus breaker
        generatorCreationInfosBusBreaker.setEquipmentId("idGenerator3");
        generatorCreationInfosBusBreaker.setPlannedOutageRate(0.5);
        generatorCreationInfosJson = TestUtils.getJsonBody(generatorCreationInfosBusBreaker, TEST_NETWORK_BUS_BREAKER_ID, null);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());

        assertApplicationStatusOK(mvcResult);
        generatorStartup = networkStoreService.getNetwork(TEST_NETWORK_BUS_BREAKER_ID, null).getGenerator("idGenerator3").getExtension(GeneratorStartup.class);
        assertNotNull(generatorStartup);
        assertEquals(Double.NaN, generatorStartup.getPlannedActivePowerSetpoint(), 0);
        assertEquals(Double.NaN, generatorStartup.getMarginalCost(), 0);
        assertEquals(0.5, generatorStartup.getPlannedOutageRate(), 0);
        assertEquals(Double.NaN, generatorStartup.getForcedOutageRate(), 0);
    }

    @Test
    void testMoveModificationInSameGroup() throws Exception {
        // create 2 modifications in a single group
        List<UUID> modificationUuidList = createSomeSwitchModifications(TEST_GROUP_ID, 2).
                stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // swap modifications: move [1] before [0]
        List<UUID> movingModificationUuidList = List.of(modificationUuidList.get(1));
        String bodyJson = getJsonBodyMove(moves(movingModificationUuidList, modificationUuidList.get(0)), NetworkCreation.VARIANT_ID);
        String url = moveUri(TEST_GROUP_ID);
        mockMvc.perform(put(url).content(bodyJson)
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        var newModificationUuidList = modificationRepository.getModifications(TEST_GROUP_ID, true).
                stream().map(ModificationInfos::getUuid).collect(Collectors.toList());
        assertNotNull(newModificationUuidList);
        Collections.reverse(newModificationUuidList); // swap => reverse order is expected
        assertEquals(modificationUuidList, newModificationUuidList);
    }

    @Test
    void testMoveModificationBetweenTwoGroups() throws Exception {
        String substationS3 = network.getLoad("v5load").getTerminal().getVoltageLevel().getSubstation().get().getId();
        String substationS1 = network.getLoad("v1load").getTerminal().getVoltageLevel().getSubstation().get().getId();
        assertEquals("s3", substationS3);
        assertEquals("s1", substationS1);

        // create 4 modifications in destination group (3 switch updates + 1 load deletion in s3)
        List<UUID> destinationModificationUuidList = ListUtils.union(
                createSomeSwitchModifications(TEST_GROUP_ID, 3).stream().map(ModificationInfos::getUuid).toList(),
                List.of(createDeletionModification(TEST_GROUP_ID, IdentifiableType.LOAD, "v5load").getUuid())
                );
        // create 1 modification in origin group (1 load deletion in s1)
        UUID originSingleModification = createDeletionModification(TEST_GROUP2_ID, IdentifiableType.LOAD, "v1load").getUuid();

        // cut origin[0] and append to destination
        List<UUID> movingModificationUuidList = List.of(originSingleModification);
        String bodyJson = getJsonBodyMove(moves(movingModificationUuidList, null), NetworkCreation.VARIANT_ID);
        String url = moveUri(TEST_GROUP_ID) + "?originGroupUuid=" + TEST_GROUP2_ID + "&build=true";
        MvcResult mvcResult = runRequestAsync(mockMvc, put(url).content(bodyJson).contentType(MediaType.APPLICATION_JSON).header(HEADER_USER_ID, TEST_USER_ID), status().isOk());

        // incremental build: deletion impacts expected, all related to the moved load deletion (dealing with "s1" substation)
        NetworkModificationsResult networkModificationsResult = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, networkModificationsResult.modificationResults().size());
        assertTrue(networkModificationsResult.modificationResults().getFirst().isPresent());
        networkModificationsResult.modificationResults().getFirst().get().getNetworkImpacts().forEach(i -> {
            assertTrue(i.isSimple());
            SimpleElementImpact simpleImpact = (SimpleElementImpact) i;
            assertEquals(Set.of(substationS1), simpleImpact.getSubstationIds());
            assertEquals(SimpleElementImpact.SimpleImpactType.DELETION, simpleImpact.getSimpleImpactType());
        });

        // check destination
        var newDestinationModificationUuidList = modificationRepository.getModifications(TEST_GROUP_ID, true).
                stream().map(ModificationInfos::getUuid).collect(Collectors.toList());
        assertNotNull(newDestinationModificationUuidList);
        // Expect: existing list + the moved one
        List<UUID> expectedDestinationModificationUuidList = ListUtils.union(destinationModificationUuidList, movingModificationUuidList);
        assertEquals(expectedDestinationModificationUuidList, newDestinationModificationUuidList);

        // check origin
        var newOriginModificationUuidList = modificationRepository.getModifications(TEST_GROUP2_ID, true).
                stream().map(ModificationInfos::getUuid).collect(Collectors.toList());
        assertNotNull(newOriginModificationUuidList);
        // Expect: empty
        assertEquals(List.of(), newOriginModificationUuidList);
    }

    @Test
    void testMoveModificationWithUnexistingId() throws Exception {
        // create 2 modifications
        List<UUID> modificationUuidList = createSomeSwitchModifications(TEST_GROUP_ID, 2).
                stream().map(ModificationInfos::getUuid).collect(Collectors.toList());

        // try to move an unexisting modification before [0]: no error, no change
        List<UUID> movingModificationUuidList = List.of(UUID.randomUUID());
        String bodyJson = getJsonBodyMove(moves(movingModificationUuidList, modificationUuidList.getFirst()), NetworkCreation.VARIANT_ID);
        String url = moveUri(TEST_GROUP_ID);

        mockMvc.perform(put(url).content(bodyJson)
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        var newModificationUuidList = modificationRepository.getModifications(TEST_GROUP_ID, true).
                stream().map(ModificationInfos::getUuid).toList();
        assertNotNull(newModificationUuidList);
        // nothing has changed in modification group
        assertEquals(modificationUuidList, newModificationUuidList);
    }

    @Test
    void testDuplicateModificationGroup() throws Exception {
        MvcResult mvcResult;
        VoltageLevelCreationInfos vl1 = ModificationCreation.getCreationVoltageLevel("s1", "vl1Id", "vl1Name");
        String bodyJson = TestUtils.getJsonBody(vl1, TEST_NETWORK_BUS_BREAKER_ID, null);
        runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());

        // create new line in voltage levels with node/breaker topology
        // between voltage level "v1" and busbar section "bus1" and
        //         voltage level "v2" and busbar section "bus2"
        CurrentLimitsInfos c1 = new CurrentLimitsInfos();
        c1.setPermanentLimit(100.0);
        CurrentLimitsInfos c2 = new CurrentLimitsInfos();
        c2.setPermanentLimit(200.0);
        LineCreationInfos lineCreationInfos = LineCreationInfos.builder()
                .equipmentId("idLine1")
                .equipmentName("nameLine1")
                .r(100.0)
                .x(100.0)
                .g1(10.0)
                .b1(10.0)
                .g2(20.0)
                .b2(20.0)
                .voltageLevelId1("v1")
                .busOrBusbarSectionId1("bus1")
                .voltageLevelId2("v2")
                .busOrBusbarSectionId2("bus2")
                .operationalLimitsGroups(
                    List.of(
                        OperationalLimitsGroupInfos.builder().id("olg1").currentLimits(c1).applicability(SIDE1).build(),
                        OperationalLimitsGroupInfos.builder().id("olg1").currentLimits(c2).applicability(SIDE2).build()
                    )
                )
                .build();
        bodyJson = TestUtils.getJsonBody(lineCreationInfos, TEST_NETWORK_BUS_BREAKER_ID, null);

        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(bodyJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        String resultAsString = mvcResult.getResponse().getContentAsString();
        testBranchCreationImpacts(mapper, resultAsString, Set.of("s1", "s2"));

        testNetworkModificationsCount(TEST_GROUP_ID, 2);

        //create a lineAttached
        LineCreationInfos attachmentLine = LineCreationInfos.builder()
                .equipmentId("attachmentLine")
                .r(50.6)
                .x(25.3)
                .build();

        LineAttachToVoltageLevelInfos lineAttachToVL = new LineAttachToVoltageLevelInfos("line3",
                10.0, "AttPointId", "attPointName", null, null, "v4",
                "1.A", attachmentLine, "nl1", "NewLine1", "nl2", "NewLine2");
        String bodyJson2 = TestUtils.getJsonBody(lineAttachToVL, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(bodyJson2).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        testNetworkModificationsCount(TEST_GROUP_ID, 3);

        //create a lineSplit
        LineSplitWithVoltageLevelInfos lineSplitWoVL = new LineSplitWithVoltageLevelInfos("line1", 10.0, null, "v4", "1.A",
                "nl11", "NewLine11", "nl12", "NewLine12");
        bodyJson2 = TestUtils.getJsonBody(lineSplitWoVL, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(bodyJson2).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        //create a generator
        GeneratorCreationInfos generatorCreationInfos = ModificationCreation.getCreationGenerator("v2", "idGenerator1", "nameGenerator1", "1B", "v2load", "LOAD", "v1");
        bodyJson2 = TestUtils.getJsonBody(generatorCreationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(bodyJson2).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testNetworkModificationsCount(TEST_GROUP_ID, 5);

        // get list of modifications
        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL);
        assertEquals(5, modifications.size());
        //stash the first modification
        String uuidString = modifications.getFirst().getUuid().toString();

        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        List<ModificationInfos> stashedModifications = modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED);
        List<ModificationInfos> modificationAfterStash = modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL)
                .stream().filter(modificationInfos -> !modificationInfos.getStashed()).toList();
        assertEquals(1, stashedModifications.size());
        assertEquals(4, modificationAfterStash.size());

        //test copy group with stashed modification
        UUID newGroupUuid = UUID.randomUUID();
        String uriStringGroups = "/v1/groups/" + TEST_GROUP_ID + "/duplicate?groupUuid=" + newGroupUuid + "&reportUuid=" + UUID.randomUUID();
        mockMvc.perform(
                post(uriStringGroups)
                        .header(HEADER_USER_ID, "user1")
                        .param("rootNetworkTags", ROOT_NETWORK_TAG)
                ).andExpect(status().isOk());
        List<ModificationInfos> stashedCopiedModifications = modificationRepository.getModifications(newGroupUuid, true, StashedFilter.STASHED);
        List<ModificationInfos> copiedModifications = modificationRepository.getModifications(newGroupUuid, true, StashedFilter.ALL);
        assertEquals(0, stashedCopiedModifications.size());
        assertEquals(4, copiedModifications.size());
        testNetworkModificationsCount(newGroupUuid, 4);
    }

    @Test
    void replaceTeePointByVoltageLevelOnLineDuplicateModificationGroupTest() throws Exception {
        LinesAttachToSplitLinesInfos linesAttachToSplitLinesInfos = new LinesAttachToSplitLinesInfos("l1", "l2", "l3", "v4", "bbs4", "nl1", "NewLine1", "nl2", "NewLine2");

        String body = TestUtils.getJsonBody(linesAttachToSplitLinesInfos, TEST_NETWORK_WITH_TEE_POINT_ID, null);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(body).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        testNetworkModificationsCount(TEST_GROUP_ID, 1);

        // test copy group
        UUID newGroupUuid = UUID.randomUUID();
        String copyGroupUriString = "/v1/groups/" + TEST_GROUP_ID + "/duplicate?groupUuid=" + newGroupUuid + "&reportUuid=" + UUID.randomUUID();
        mockMvc.perform(
                post(copyGroupUriString)
                        .param("rootNetworkTags", ROOT_NETWORK_TAG)
                        .header(HEADER_USER_ID, "user1")
                ).andExpect(status().isOk());

        testNetworkModificationsCount(newGroupUuid, 1);
    }

    @Test
    void testGroupDuplication() throws Exception {
        // create new load in voltage level with node/breaker topology (in voltage level "v2" and busbar section "1B")
        LoadCreationInfos loadCreationInfos = LoadCreationInfos.builder()
                .equipmentId("idLoad1")
                .equipmentName("nameLoad1")
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .loadType(LoadType.AUXILIARY)
                .p0(100.0)
                .q0(60.0)
                .connectionDirection(ConnectablePosition.Direction.BOTTOM)
                .connectionName("bottom")
                .build();
        String loadCreationInfosJson = TestUtils.getJsonBody(loadCreationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        MvcResult mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(loadCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        assertNotNull(network.getLoad("idLoad1"));  // load was created
        testNetworkModificationsCount(TEST_GROUP_ID, 1);

        UUID duplicatedGroupUuid = UUID.randomUUID();
        String uriStringGroups = "/v1/groups/" + TEST_GROUP_ID + "/duplicate?groupUuid=" + duplicatedGroupUuid + "&reportUuid=" + TEST_REPORT_ID + "&reporterId=" + UUID.randomUUID();
        mockMvc.perform(
                post(uriStringGroups)
                        .header(HEADER_USER_ID, "user1")
                        .param("rootNetworkTags", ROOT_NETWORK_TAG)
                ).andExpect(status().isOk());
        testNetworkModificationsCount(duplicatedGroupUuid, 1);

        // duplicating a group that does not exist does nothing, not even creating the target group
        UUID targetOfUnexistingGroupUuid = UUID.randomUUID();
        uriStringGroups = "/v1/groups/" + UUID.randomUUID() + "/duplicate?groupUuid=" + targetOfUnexistingGroupUuid + "&reportUuid=" + TEST_REPORT_ID + "&reporterId=" + UUID.randomUUID();
        mockMvc.perform(
                post(uriStringGroups)
                        .header(HEADER_USER_ID, "user1")
                        .param("rootNetworkTags", ROOT_NETWORK_TAG)
        ).andExpect(status().isOk());
        assertFalse(networkModificationService.getModificationGroups().contains(targetOfUnexistingGroupUuid));

        // copying from a container that does not exist fails, without creating the target group
        String copyBody = mapper.writeValueAsString(org.springframework.data.util.Pair.of(List.of(), List.of()));
        mockMvc.perform(put("/v1/groups/{targetContainerUuid}/network-modifications/copy", targetOfUnexistingGroupUuid)
                .param("sourceContainerUuid", UUID.randomUUID().toString())
                .content(copyBody)
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isNotFound())
            .andExpect(result -> assertEquals(MODIFICATION_CONTAINER_NOT_FOUND,
                ((NetworkModificationServerException) result.getResolvedException()).getBusinessErrorCode()));
        assertFalse(networkModificationService.getModificationGroups().contains(targetOfUnexistingGroupUuid));
    }

    private static LoadCreationInfos buildLoadCreation(String equipmentId) {
        return LoadCreationInfos.builder()
                .equipmentId(equipmentId)
                .equipmentName("name" + equipmentId)
                .voltageLevelId("v2")
                .busOrBusbarSectionId("1B")
                .loadType(LoadType.AUXILIARY)
                .p0(100.0)
                .q0(60.0)
                .connectionDirection(ConnectablePosition.Direction.BOTTOM)
                .connectionName("bottom")
                .build();
    }

    private ResultActions postGroupsDuplication(Map<UUID, UUID> targetGroupUuidBySourceGroupUuid) throws Exception {
        return mockMvc.perform(post("/v1/groups/duplication")
                .content(mapper.writeValueAsString(targetGroupUuidBySourceGroupUuid))
                .contentType(MediaType.APPLICATION_JSON));
    }

    @Test
    void testGroupsDuplication() throws Exception {
        List<ModificationInfos> group1Modifications = modificationRepository.saveModificationInfos(TEST_GROUP_ID,
                List.of(buildLoadCreation("load1"), buildLoadCreation("load2")), List.of(ROOT_NETWORK_TAG));
        modificationRepository.saveModificationInfos(TEST_GROUP2_ID, List.of(buildLoadCreation("load3")), List.of(ROOT_NETWORK_TAG));
        // an empty group
        modificationRepository.saveModificationInfos(TEST_GROUP3_ID, List.of(), List.of(ROOT_NETWORK_TAG));
        // the stashed modifications are not copied
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", group1Modifications.getFirst().getUuid().toString())
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());

        UUID target1 = UUID.randomUUID();
        UUID target2 = UUID.randomUUID();
        UUID target3 = UUID.randomUUID();
        postGroupsDuplication(Map.of(TEST_GROUP_ID, target1, TEST_GROUP2_ID, target2, TEST_GROUP3_ID, target3))
                .andExpect(status().isOk());

        // deep copies: new modifications with the same content
        List<ModificationInfos> copies1 = modificationRepository.getModifications(target1, false, StashedFilter.ALL);
        assertEquals(1, copies1.size());
        assertEquals("load2", ((LoadCreationInfos) copies1.getFirst()).getEquipmentId());
        assertNotEquals(group1Modifications.get(1).getUuid(), copies1.getFirst().getUuid());
        List<ModificationInfos> copies2 = modificationRepository.getModifications(target2, false, StashedFilter.ALL);
        assertEquals(1, copies2.size());
        assertEquals("load3", ((LoadCreationInfos) copies2.getFirst()).getEquipmentId());
        // the target of an empty group is created, empty
        assertTrue(networkModificationService.getModificationGroups().contains(target3));
        testNetworkModificationsCount(target3, 0);
        // the source groups are left untouched
        assertEquals(2, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.ALL).size());
        testNetworkModificationsCount(TEST_GROUP2_ID, 1);

        // the copies are independent from their source
        mockMvc.perform(delete("/v1/groups/{groupUuid}", TEST_GROUP2_ID).header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals("load3", ((LoadCreationInfos) modificationRepository.getModifications(target2, false, StashedFilter.ALL).getFirst()).getEquipmentId());
    }

    @Test
    void testGroupsDuplicationWithUnknownSourceGroup() throws Exception {
        modificationRepository.saveModificationInfos(TEST_GROUP_ID, List.of(buildLoadCreation("load1")), List.of(ROOT_NETWORK_TAG));
        UUID unknownGroup = UUID.randomUUID();
        UUID target1 = UUID.randomUUID();
        UUID target2 = UUID.randomUUID();

        postGroupsDuplication(Map.of(TEST_GROUP_ID, target1, unknownGroup, target2))
                .andExpect(status().isNotFound())
                .andExpect(result -> assertEquals(MODIFICATION_GROUPS_NOT_FOUND,
                        ((NetworkModificationServerException) result.getResolvedException()).getBusinessErrorCode()))
                .andExpect(result -> assertTrue(result.getResolvedException().getMessage().contains(unknownGroup.toString())));

        // nothing is duplicated
        List<UUID> groups = networkModificationService.getModificationGroups();
        assertFalse(groups.contains(target1));
        assertFalse(groups.contains(target2));
    }

    @Test
    void testGroupsDuplicationWithExistingTargetGroup() throws Exception {
        modificationRepository.saveModificationInfos(TEST_GROUP_ID, List.of(buildLoadCreation("load1")), List.of(ROOT_NETWORK_TAG));
        modificationRepository.saveModificationInfos(TEST_GROUP2_ID, List.of(buildLoadCreation("load2")), List.of(ROOT_NETWORK_TAG));
        UUID target1 = UUID.randomUUID();

        postGroupsDuplication(Map.of(TEST_GROUP_ID, target1, TEST_GROUP2_ID, TEST_GROUP_ID))
                .andExpect(status().isConflict())
                .andExpect(result -> assertEquals(MODIFICATION_GROUPS_ALREADY_EXIST,
                        ((NetworkModificationServerException) result.getResolvedException()).getBusinessErrorCode()));

        // nothing is duplicated, neither in the new target group nor in the existing one
        assertFalse(networkModificationService.getModificationGroups().contains(target1));
        testNetworkModificationsCount(TEST_GROUP_ID, 1);

        // a group can not be duplicated into itself
        postGroupsDuplication(Map.of(TEST_GROUP_ID, TEST_GROUP_ID))
                .andExpect(status().isConflict());
        testNetworkModificationsCount(TEST_GROUP_ID, 1);
    }

    @Test
    void testGroupsDuplicationWithSharedTargetGroup() throws Exception {
        modificationRepository.saveModificationInfos(TEST_GROUP_ID, List.of(buildLoadCreation("load1")), List.of(ROOT_NETWORK_TAG));
        modificationRepository.saveModificationInfos(TEST_GROUP2_ID, List.of(buildLoadCreation("load2")), List.of(ROOT_NETWORK_TAG));
        UUID target = UUID.randomUUID();

        postGroupsDuplication(Map.of(TEST_GROUP_ID, target, TEST_GROUP2_ID, target))
                .andExpect(status().isBadRequest())
                .andExpect(result -> assertEquals(MODIFICATION_GROUPS_DUPLICATION_ARGUMENT_ERROR,
                        ((NetworkModificationServerException) result.getResolvedException()).getBusinessErrorCode()));
        assertFalse(networkModificationService.getModificationGroups().contains(target));

        // a missing target group
        Map<UUID, UUID> withMissingTarget = new HashMap<>();
        withMissingTarget.put(TEST_GROUP_ID, null);
        postGroupsDuplication(withMissingTarget)
                .andExpect(status().isBadRequest());

        // nothing to duplicate
        postGroupsDuplication(Map.of()).andExpect(status().isOk());
    }

    @Test
    void testTombstonedEquipmentInfos() throws Exception {
        MvcResult mvcResult;

        assertTrue(equipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID, NetworkCreation.VARIANT_ID).isEmpty());
        assertTrue(equipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID_2, VariantManagerConstants.INITIAL_VARIANT_ID).isEmpty());
        assertTrue(tombstonedEquipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID, NetworkCreation.VARIANT_ID).isEmpty());
        assertTrue(tombstonedEquipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID_2, VariantManagerConstants.INITIAL_VARIANT_ID).isEmpty());

        EquipmentDeletionInfos equipmentDeletionInfos = EquipmentDeletionInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v1load")
                .build();
        String equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);

        // delete load
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.LOAD, "v1load", "v1b1", "v1d1", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 1);

        // Test delete load on not yet existing variant VARIANT_NOT_EXISTING_ID :
        // Only the modification should be added in the database but the load cannot be deleted
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.LOAD);
        equipmentDeletionInfos.setEquipmentId("v3load");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VARIANT_NOT_EXISTING_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        Optional<NetworkModificationsResult> networkModificationsResult = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertTrue(networkModificationsResult.isPresent());
        assertFalse(networkModificationsResult.get().modificationResults().isEmpty());
        assertEquals(1, networkModificationsResult.get().modificationResults().size());
        assertTrue(networkModificationsResult.get().modificationResults().getFirst().isEmpty());  // no modification apply
        assertNotNull(network.getLoad("v3load"));  // load was not deleted
        testNetworkModificationsCount(TEST_GROUP_ID, 2);  // new modification stored in the database

        // delete shunt compensator
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.SHUNT_COMPENSATOR);
        equipmentDeletionInfos.setEquipmentId("v2shunt");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.SHUNT_COMPENSATOR, "v2shunt", "v2bshunt", "v2dshunt", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 3);

        // delete generator
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.GENERATOR);
        equipmentDeletionInfos.setEquipmentId("idGenerator");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.GENERATOR, "idGenerator", "v2bgenerator", "v2dgenerator", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 4);

        // delete line
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.LINE);
        equipmentDeletionInfos.setEquipmentId("line2");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testBranchDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.LINE, "line2", "v1bl2", "v1dl2", "s1", "v3bl2", "v3dl2", "s2");
        testNetworkModificationsCount(TEST_GROUP_ID, 5);

        // delete two windings transformer
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.TWO_WINDINGS_TRANSFORMER);
        equipmentDeletionInfos.setEquipmentId("trf1");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testBranchDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.TWO_WINDINGS_TRANSFORMER, "trf1", "v1btrf1", "v1dtrf1", "s1", "v2btrf1", "v2dtrf1", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 6);

        // delete three windings transformer
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.THREE_WINDINGS_TRANSFORMER);
        equipmentDeletionInfos.setEquipmentId("trf6");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        test3WTDeletionImpacts(mvcResult.getResponse().getContentAsString(), "trf6", "v1btrf6", "v1dtrf6", "v2btrf6", "v2dtrf6", "v4btrf6", "v4dtrf6", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 7);

        // delete static var compensator
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.STATIC_VAR_COMPENSATOR);
        equipmentDeletionInfos.setEquipmentId("v3Compensator");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.STATIC_VAR_COMPENSATOR, "v3Compensator", "v3bCompensator", "v3dCompensator", "s2");
        testNetworkModificationsCount(TEST_GROUP_ID, 8);

        // delete battery
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.BATTERY);
        equipmentDeletionInfos.setEquipmentId("v3Battery");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.BATTERY, "v3Battery", "v3bBattery", "v3dBattery", "s2");
        testNetworkModificationsCount(TEST_GROUP_ID, 9);

        // delete boundary line
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.BOUNDARY_LINE);
        equipmentDeletionInfos.setEquipmentId("v2Boundary");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        testConnectableDeletionImpacts(mvcResult.getResponse().getContentAsString(), IdentifiableType.BOUNDARY_LINE, "v2Boundary", "v2bboundary", "v2dboundary", "s1");
        testNetworkModificationsCount(TEST_GROUP_ID, 10);

        // delete hvdc line => also delete converter stations
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.HVDC_LINE);
        equipmentDeletionInfos.setEquipmentId("hvdcLine");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        List<AbstractBaseImpact> expectedImpacts = createMultipleDeletionImpacts(
            List.of(
                Pair.of(IdentifiableType.HVDC_LINE, "hvdcLine"),
                Pair.of(IdentifiableType.HVDC_CONVERTER_STATION, "v1lcc"), Pair.of(IdentifiableType.HVDC_CONVERTER_STATION, "v2vsc"),
                Pair.of(IdentifiableType.SWITCH, "v1blcc"), Pair.of(IdentifiableType.SWITCH, "v1dlcc"),
                Pair.of(IdentifiableType.SWITCH, "v2bvsc"), Pair.of(IdentifiableType.SWITCH, "v2dvsc")
            ),
            Set.of("s1")
        );
        testMultipleDeletionImpacts(mvcResult.getResponse().getContentAsString(), expectedImpacts);
        testNetworkModificationsCount(TEST_GROUP_ID, 11);

        // delete voltage level
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.VOLTAGE_LEVEL);
        equipmentDeletionInfos.setEquipmentId("v5");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        expectedImpacts = createMultipleDeletionImpacts(
            List.of(
                Pair.of(IdentifiableType.VOLTAGE_LEVEL, "v5"), Pair.of(IdentifiableType.BUSBAR_SECTION, "1A1"),
                Pair.of(IdentifiableType.GENERATOR, "v5generator"), Pair.of(IdentifiableType.LOAD, "v5load"),
                Pair.of(IdentifiableType.SHUNT_COMPENSATOR, "v5shunt"), Pair.of(IdentifiableType.STATIC_VAR_COMPENSATOR, "v5Compensator")
            ),
            Set.of("s3")
        );
        testMultipleDeletionImpacts(mvcResult.getResponse().getContentAsString(), expectedImpacts);
        testNetworkModificationsCount(TEST_GROUP_ID, 12);

        // delete substation
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.SUBSTATION);
        equipmentDeletionInfos.setEquipmentId("s3");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        expectedImpacts = createMultipleDeletionImpacts(
            List.of(
                Pair.of(IdentifiableType.SUBSTATION, "s3"),
                Pair.of(IdentifiableType.VOLTAGE_LEVEL, "v6"), Pair.of(IdentifiableType.BUSBAR_SECTION, "1B1"),
                Pair.of(IdentifiableType.GENERATOR, "v6generator"), Pair.of(IdentifiableType.LOAD, "v6load"),
                Pair.of(IdentifiableType.SHUNT_COMPENSATOR, "v6shunt"), Pair.of(IdentifiableType.STATIC_VAR_COMPENSATOR, "v6Compensator")
            ),
            Set.of("s3")
        );
        testMultipleDeletionImpacts(mvcResult.getResponse().getContentAsString(), expectedImpacts);
        testNetworkModificationsCount(TEST_GROUP_ID, 13);

        // delete substation with lines
        equipmentDeletionInfos.setEquipmentType(IdentifiableType.SUBSTATION);
        equipmentDeletionInfos.setEquipmentId("s2");
        equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);
        expectedImpacts = new ArrayList<>();
        // Two winding transformer trf2 (in s1) is regulating on v3load (in s2), resetting regulation on delete of v3load adds a modification impact on the substation s1
        expectedImpacts.add(createModificationImpactType(IdentifiableType.SUBSTATION, "s1", Set.of("s1")));
        expectedImpacts.addAll(createMultipleDeletionImpacts(
            List.of(
                Pair.of(IdentifiableType.SUBSTATION, "s2"), Pair.of(IdentifiableType.VOLTAGE_LEVEL, "v3"),
                Pair.of(IdentifiableType.BUSBAR_SECTION, "3A"), Pair.of(IdentifiableType.LOAD, "v3load"),
                Pair.of(IdentifiableType.SWITCH, "v3d1"), Pair.of(IdentifiableType.SWITCH, "v3b1"),
                Pair.of(IdentifiableType.SWITCH, "v3bl1"), Pair.of(IdentifiableType.SWITCH, "v3dl1"),
                Pair.of(IdentifiableType.SWITCH, "v3bl3"), Pair.of(IdentifiableType.SWITCH, "v3dl3")
            ),
            Set.of("s2")
        ));
        expectedImpacts.addAll(createMultipleDeletionImpacts(
            List.of(
                Pair.of(IdentifiableType.SWITCH, "v1bl3"), Pair.of(IdentifiableType.SWITCH, "v1dl3"),
                Pair.of(IdentifiableType.SWITCH, "v4bl1"), Pair.of(IdentifiableType.SWITCH, "v4dl1")
            ),
            Set.of("s1")
        ));
        expectedImpacts.addAll(createMultipleDeletionImpacts(
            List.of(Pair.of(IdentifiableType.LINE, "line1"), Pair.of(IdentifiableType.LINE, "line3")), Set.of("s1", "s2")
        ));
        testMultipleDeletionImpacts(mvcResult.getResponse().getContentAsString(), expectedImpacts);
        testNetworkModificationsCount(TEST_GROUP_ID, 14);

        assertTrue(equipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID).isEmpty());
        // switches and bus bar sections are not indexed in ElasticSearch
        assertEquals(28, tombstonedEquipmentInfosRepository.findAllByNetworkUuidAndVariantId(TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID).size());
    }

    private void testConnectableDeletionImpacts(String resultAsString,
                                                IdentifiableType connectableType, String connectableId,
                                                String breakerId, String disconnectorId, String substationId) throws JsonProcessingException {
        TestImpactUtils.testConnectableDeletionImpacts(mapper, resultAsString, connectableType, connectableId, breakerId, disconnectorId, substationId);

        // Connectable and switches have been removed from network
        assertNull(network.getIdentifiable(connectableId));
        assertNull(network.getSwitch(breakerId));
        assertNull(network.getSwitch(disconnectorId));

        // Connectable have been added as TombstonedEquipmentInfos in ElasticSearch
        // switches are not indexed in ElasticSearch
        assertTrue(existTombstonedEquipmentInfos(connectableId, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
    }

    private void testBranchDeletionImpacts(String resultAsString,
                                           IdentifiableType branchType, String branchId,
                                           String breakerId1, String disconnectorId1, String substationId1,
                                           String breakerId2, String disconnectorId2, String substationId2) throws JsonProcessingException {
        TestImpactUtils.testBranchDeletionImpacts(mapper, resultAsString, branchType, branchId, breakerId1, disconnectorId1, substationId1, breakerId2, disconnectorId2, substationId2);

        // line and switches have been removed from network
        assertNull(network.getBranch(branchId));
        assertNull(network.getSwitch(breakerId1));
        assertNull(network.getSwitch(disconnectorId1));
        assertNull(network.getSwitch(breakerId2));
        assertNull(network.getSwitch(disconnectorId2));

        // line have been added as TombstonedEquipmentInfos in ElasticSearch
        // switches are not indexed in ElasticSearch
        assertTrue(existTombstonedEquipmentInfos(branchId, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId1, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId1, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId2, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId2, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
    }

    private void test3WTDeletionImpacts(String resultAsString, String w3tId,
                                        String breakerId1, String disconnectorId1,
                                        String breakerId2, String disconnectorId2,
                                        String breakerId3, String disconnectorId3,
                                        String substationId) throws JsonProcessingException {
        TestImpactUtils.test3WTDeletionImpacts(mapper, resultAsString, w3tId, breakerId1, disconnectorId1, breakerId2, disconnectorId2, breakerId3, disconnectorId3, substationId);

        // 3 windings transformer and switches have been removed from network
        assertNull(network.getThreeWindingsTransformer(w3tId));
        assertNull(network.getSwitch(breakerId1));
        assertNull(network.getSwitch(disconnectorId1));
        assertNull(network.getSwitch(breakerId2));
        assertNull(network.getSwitch(disconnectorId2));
        assertNull(network.getSwitch(breakerId3));
        assertNull(network.getSwitch(disconnectorId3));

        // 3 windings transformer have been added as TombstonedEquipmentInfos in ElasticSearch
        // switches are not indexed in ElasticSearch
        assertTrue(existTombstonedEquipmentInfos(w3tId, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId1, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId1, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId1, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId2, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId2, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(breakerId3, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
        assertFalse(existTombstonedEquipmentInfos(disconnectorId3, TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
    }

    private void testMultipleDeletionImpacts(String networkModificationResultAsString, List<AbstractBaseImpact> expectedImpacts) throws Exception {
        for (AbstractBaseImpact impact : expectedImpacts) {
            if (impact instanceof SimpleElementImpact simpleImpact && simpleImpact.isDeletion()) {
                // Equipment has been removed from network
                assertNull(network.getIdentifiable(simpleImpact.getElementId()));

                // Equipment has been added as TombstonedEquipmentInfos in ElasticSearch except for excluded types
                if (getIndexedEquipmentTypes().contains(simpleImpact.getElementType())) {
                    assertTrue(existTombstonedEquipmentInfos(simpleImpact.getElementId(), TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
                } else {
                    assertFalse(existTombstonedEquipmentInfos(simpleImpact.getElementId(), TEST_NETWORK_ID, VariantManagerConstants.INITIAL_VARIANT_ID));
                }
            }
        }

        TestImpactUtils.testElementImpacts(mapper, networkModificationResultAsString, expectedImpacts);
    }

    private void testNetworkModificationsCount(UUID groupUuid, int actualSize) throws Exception {
        MvcResult mvcResult;
        String resultAsString;
        // get all modifications for the given group of a network
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", groupUuid).contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk()).andReturn();
        resultAsString = mvcResult.getResponse().getContentAsString();
        List<ModificationInfos> modificationsTestGroupId = mapper.readValue(resultAsString, new TypeReference<>() { });
        assertEquals(actualSize, modificationsTestGroupId.size());
    }

    @Test
    void shouldGetPosition() {
        var network = networkStoreService.getNetwork(TEST_NETWORK_ID, null);
        var network2 = networkStoreService.getNetwork(TEST_NETWORK_MIXED_TOPOLOGY_ID, null);
        var vl = network.getVoltageLevel("v2");
        var vl2 = network2.getVoltageLevel("v2");
        assertEquals(11, vl.getConnectableCount());
        assertEquals(0, vl2.getConnectableCount());
        assertNotNull(network.getBusbarSection("1B"));
        assertNotNull(network.getBusbarSection("1.1"));

        var result = ModificationUtils.getInstance().getPosition("1B", network, vl);
        var result2 = ModificationUtils.getInstance().getPosition("1.1", network2, vl2);
        assertEquals(15, result);
        assertEquals(10, result2);

        ModificationUtils modificationUtils = ModificationUtils.getInstance();
        String errorMessage = assertThrows(NetworkModificationException.class, () -> modificationUtils.getPosition("invalidBbsId", network, vl)).getMessage();
        assertEquals(new NetworkModificationException(BUSBAR_SECTION_NOT_FOUND, "invalidBbsId").getMessage(), errorMessage);
    }

    @Test
    void testGetPositionAfterAndBefore() {
        Network testNetwork = new NetworkFactoryImpl().createNetwork("testNetwork", "test");
        Substation s1 = testNetwork.newSubstation().setId("s1").setName("s1").setCountry(Country.FR).add();
        VoltageLevel v1 = s1.newVoltageLevel().setId("v1").setName("v1").setTopologyKind(TopologyKind.NODE_BREAKER).setNominalV(380.).add();
        BusbarSection bbs1 = v1.getNodeBreakerView().newBusbarSection().setId("bbs1").setName("bbs1").setNode(0).add();
        bbs1.newExtension(BusbarSectionPositionAdder.class).withBusbarIndex(1).withSectionIndex(1).add();
        BusbarSection bbs2 = v1.getNodeBreakerView().newBusbarSection().setId("bbs2").setName("bbs2").setNode(1).add();
        bbs2.newExtension(BusbarSectionPositionAdder.class).withBusbarIndex(1).withSectionIndex(2).add();

        Load load1 = v1.newLoad().setId("load1").setName("load1").setNode(2).setP0(1.).setQ0(1.).add();
        load1.newExtension(ConnectablePositionAdder.class).newFeeder().withName("load1").withOrder(1).withDirection(ConnectablePosition.Direction.TOP).add().add();
        v1.getNodeBreakerView().newSwitch().setId("switch1").setName("switch1").setKind(SwitchKind.BREAKER).setRetained(false).setOpen(false).setFictitious(false).setNode1(0).setNode2(2).add();
        Load load2 = v1.newLoad().setId("load2").setName("load2").setNode(3).setP0(1.).setQ0(1.).add();
        load2.newExtension(ConnectablePositionAdder.class).newFeeder().withName("load2").withOrder(2).withDirection(ConnectablePosition.Direction.TOP).add().add();
        v1.getNodeBreakerView().newSwitch().setId("switch2").setName("switch2").setKind(SwitchKind.BREAKER).setRetained(false).setOpen(false).setFictitious(false).setNode1(1).setNode2(3).add();

        assertEquals(0, ModificationUtils.getInstance().getPosition("bbs1", testNetwork, v1));
    }

    @Test
    void testCreateVoltageInitModification() throws Exception {
        // Create the modification
        VoltageInitModificationInfos modificationsInfos1 = VoltageInitModificationInfos.builder()
            .stashed(false)
            .batteries(List.of(
                    VoltageInitBatteryModificationInfos.builder()
                        .batteryId("v1Battery")
                        .targetQ(10.)
                        .build(),
                    VoltageInitBatteryModificationInfos.builder()
                        .batteryId("v2Battery")
                        .targetV(226.)
                        .build()
                )
            )
            .generators(List.of(
                VoltageInitGeneratorModificationInfos.builder()
                    .generatorId("G1")
                    .targetQ(10.)
                    .build(),
                VoltageInitGeneratorModificationInfos.builder()
                    .generatorId("G2")
                    .targetV(226.)
                    .build()))
            .transformers(List.of(
                VoltageInitTransformerModificationInfos.builder()
                    .transformerId("2WT1")
                    .ratioTapChangerPosition(3)
                    .build(),
                VoltageInitTransformerModificationInfos.builder()
                    .transformerId("3WT1")
                    .ratioTapChangerPosition(1)
                    .ratioTapChangerTargetV(225.)
                    .legSide(ThreeSides.TWO)
                    .build()))
            .staticVarCompensators(List.of(
                VoltageInitStaticVarCompensatorModificationInfos.builder()
                    .staticVarCompensatorId("SVC1")
                    .reactivePowerSetpoint(50.)
                    .build(),
                VoltageInitStaticVarCompensatorModificationInfos.builder()
                    .staticVarCompensatorId("SVC2")
                    .voltageSetpoint(374.)
                    .build()))
            .vscConverterStations(List.of(
                VoltageInitVscConverterStationModificationInfos.builder()
                    .vscConverterStationId("VSC1")
                    .reactivePowerSetpoint(40.)
                    .build(),
                VoltageInitVscConverterStationModificationInfos.builder()
                    .vscConverterStationId("VSC2")
                    .voltageSetpoint(224.)
                    .build()))
            .shuntCompensators(List.of(
                VoltageInitShuntCompensatorModificationInfos.builder()
                    .shuntCompensatorId("v2shunt")
                    .sectionCount(1)
                    .connect(true)
                    .targetV(225.)
                    .build(),
                VoltageInitShuntCompensatorModificationInfos.builder()
                    .shuntCompensatorId("v5shunt")
                    .sectionCount(0)
                    .connect(false)
                    .build(),
                VoltageInitShuntCompensatorModificationInfos.builder()
                    .shuntCompensatorId("v6shunt")
                    .sectionCount(1)
                    .connect(false)
                    .targetV(380.)
                    .build()))
            .buses(List.of(
                VoltageInitBusModificationInfos.builder()
                    .voltageLevelId("v1")
                    .busId("1.1")
                    .v(225.)
                    .angle(0.)
                    .build(),
                VoltageInitBusModificationInfos.builder()
                    .voltageLevelId("v1")
                    .busId("1.2")
                    .v(226.)
                    .angle(0.6)
                    .build()))
            .rootNetworkName("rootNetwork")
            .nodeName("node")
            .computationDate(Instant.now())
            .build();

        UUID groupUuid = UUID.randomUUID();
        mockMvc.perform(post(URI_NETWORK_MODIF_BASE)
                .queryParam("groupUuid", groupUuid.toString())
                .content(objectWriter.writeValueAsString(org.springframework.data.util.Pair.of(modificationsInfos1, List.of())))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());

        // Get the modifications
        MvcResult mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=false", groupUuid)).andExpectAll(
                status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        List<VoltageInitModificationInfos> modificationsInfos2 = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, modificationsInfos2.size());
        assertThat(modificationsInfos2.getFirst()).recursivelyEquals(modificationsInfos1);
    }

    @Test
    void testDeleteStashedNetworkModifications() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos loadModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentAttributeName("v1load")
                .equipmentId("v1load")
                .build();
        String loadModificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(loadModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        List<ModificationInfos> modifications = modificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(1, modifications.size());
        String uuidString = modifications.getFirst().getUuid().toString();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED).size());
        String body = objectMapper.writeValueAsString(List.of(TEST_GROUP_ID.toString()));
        mockMvc.perform(delete("/v1/groups/stashed-modifications")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(body)
                .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        assertEquals(0, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED).size());
        mockMvc.perform(delete("/v1/groups/stashed-modifications")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(objectMapper.writeValueAsString(List.of(UUID.randomUUID().toString()).toArray(new String[0])))
                .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
    }

    @Test
    void testDeleteAllStashedNetworkModifications() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos loadModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v1load")
                .build();

        // create some modifications with several groups
        String modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI_2).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI_2).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI_3).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        // check creation
        List<ModificationInfos> modificationsGroup1 = modificationRepository.getModifications(TEST_GROUP_ID, true);
        assertEquals(1, modificationsGroup1.size());
        List<ModificationInfos> modificationsGroup2 = modificationRepository.getModifications(TEST_GROUP2_ID, true);
        assertEquals(2, modificationsGroup2.size());
        List<ModificationInfos> modificationsGroup3 = modificationRepository.getModifications(TEST_GROUP3_ID, true);
        assertEquals(1, modificationsGroup3.size());
        String uuidString = modificationsGroup1.getFirst().getUuid().toString();

        // stash
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP_ID.toString())
                        .queryParam("uuids", uuidString)
                        .queryParam("stashed", "true"))
                .andExpect(status().isOk());
        String uuidString2 = modificationsGroup2.getFirst().getUuid().toString();
        mockMvc.perform(put(URI_NETWORK_MODIF_BASE)
                        .header(HEADER_USER_ID, "user1")
                        .queryParam("groupUuid", TEST_GROUP2_ID.toString())
                        .queryParam("uuids", uuidString2)
                        .queryParam("stashed", "true")
                        .header(HEADER_USER_ID, TEST_USER_ID))
                .andExpect(status().isOk());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP_ID, true, StashedFilter.STASHED).size());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP2_ID, true, StashedFilter.STASHED).size());
        assertEquals(0, modificationRepository.getModifications(TEST_GROUP3_ID, true, StashedFilter.STASHED).size());

        // remove
        String body = mapper.writeValueAsString(List.of(TEST_GROUP_ID, TEST_GROUP2_ID));
        mockMvc.perform(delete("/v1/groups/stashed-modifications")
                .content(body)
                .header(HEADER_USER_ID, TEST_USER_ID)
                .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());
        assertEquals(0, modificationRepository.getModifications(TEST_GROUP_ID, true).size());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP2_ID, true).size());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP3_ID, true).size());
    }

    @Test
    void testDeleteSeveralGroups() throws Exception {
        MvcResult mvcResult;
        EquipmentAttributeModificationInfos loadModificationInfos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v1load")
                .build();

        // create some modifications with several groups
        String modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI_2).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        modificationInfosJson = TestUtils.getJsonBody(loadModificationInfos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        mvcResult = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI_3).content(modificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult);

        // remove the first two groups
        String body = mapper.writeValueAsString(List.of(TEST_GROUP_ID, TEST_GROUP2_ID));
        mockMvc.perform(delete("/v1/groups").header(HEADER_USER_ID, TEST_USER_ID)
                        .content(body)
                        .header(HEADER_USER_ID, TEST_USER_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk());

        assertEquals(1, modificationRepository.getModificationGroupsUuids().size());
        assertEquals(TEST_GROUP3_ID, modificationRepository.getModificationGroupsUuids().getFirst());
        assertEquals(1, modificationRepository.getModifications(TEST_GROUP3_ID, true).size());
    }

    @Test
    void testGetModificationsCount() throws Exception {
        MvcResult mvcResult;
        createSomeSwitchModifications(TEST_GROUP_ID, 3);
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications-count", TEST_GROUP_ID)
                .queryParam("stashed", "false"))
            .andExpect(status().isOk()).andReturn();
        assertEquals(3, Integer.parseInt(mvcResult.getResponse().getContentAsString()));

        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications-count", TEST_GROUP_ID)
                .queryParam("stashed", "true"))
            .andExpect(status().isOk()).andReturn();
        assertEquals(0, Integer.parseInt(mvcResult.getResponse().getContentAsString()));

        //Test for stashed parameter default value
        mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications-count", TEST_GROUP_ID))
            .andExpect(status().isOk()).andReturn();
        assertEquals(3, Integer.parseInt(mvcResult.getResponse().getContentAsString()));
    }

    @Test
    void testMetadata() throws Exception {
        // create a single switch attribute modification in a group
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID switchModificationId = modificationList.getFirst().getUuid();

        MvcResult mvcResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/metadata?ids={id}", switchModificationId)
                    .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        List<ModificationMetadata> metadata = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, metadata.size());
        assertEquals(switchModificationId, metadata.getFirst().getId());
        assertEquals(EQUIPMENT_ATTRIBUTE_MODIFICATION, metadata.getFirst().getType());
    }

    @Test
    void testGetCompositeMetadata() throws Exception {
        // create a single switch attribute modification in a group
        UUID compositeUuid = createComposite(createSomeSwitchModifications(TEST_GROUP_ID, 2).stream().map(ModificationInfos::getUuid).toList());

        // update name and description
        modificationRepository.updateModificationNameAndDescription(compositeUuid, ModificationMetadata.builder()
                .name("new name")
                .description("new description")
                .build());

        MvcResult mvcResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/metadata?ids={id}", compositeUuid)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        List<ModificationMetadata> metadata = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, metadata.size());
        assertEquals(compositeUuid, metadata.getFirst().getId());
        assertEquals(COMPOSITE_MODIFICATION, metadata.getFirst().getType());
        assertEquals("new name", metadata.getFirst().getName());
        assertEquals("new description", metadata.getFirst().getDescription());
    }

    @Test
    void testVerifyModifications() throws Exception {
        // create a single switch attribute modification in a group
        List<ModificationInfos> modificationList = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID switchModificationId = modificationList.getFirst().getUuid();

        createSomeSwitchModifications(TEST_GROUP2_ID, 1);

        // try to verify unexisting modification
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP_ID)
            .param("uuids", UUID.randomUUID().toString()))
            .andExpect(status().isNotFound());

        // try to verify invalid modification
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP2_ID)
                .param("uuids", switchModificationId.toString()))
            .andExpect(status().isNotFound());

        // try to verify in unexisting container
        UUID unexistingContainerUuid = UUID.randomUUID();
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", unexistingContainerUuid)
                .param("uuids", switchModificationId.toString()))
            .andExpect(status().isNotFound())
            .andExpect(result -> assertEquals(MODIFICATION_CONTAINER_NOT_FOUND,
                ((NetworkModificationServerException) result.getResolvedException()).getBusinessErrorCode()));

        // try to verify valid modification
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP_ID)
                .param("uuids", switchModificationId.toString()))
            .andExpect(status().isOk());
    }

    @Test
    void testVerifyModificationsInsideComposite() throws Exception {
        UUID modificationInCompositeId = createSomeSwitchModifications(TEST_GROUP_ID, 1).getFirst().getUuid();
        assembleModificationsIntoComposite(List.of(modificationInCompositeId));
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP_ID)
                        .param("uuids", modificationInCompositeId.toString()))
                .andExpect(status().isOk());
    }

    @Test
    void testVerifyModificationsThroughReference() throws Exception {
        // the reference is at the root level
        UUID leafUuid = createSomeSwitchModifications(TEST_GROUP_ID, 1).getFirst().getUuid();
        String compositeUuid = assembleModificationsIntoComposite(List.of(leafUuid));
        ModificationReferenceData refData = shareCompositeIntoGroup(TEST_GROUP_ID, compositeUuid, "Test Reference");
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP_ID)
                        .param("uuids", leafUuid.toString()))
                .andExpect(status().isOk());

        // the reference is inside a composite which is at the root level
        assembleModificationsIntoComposite(List.of(refData.modificationUuid()));
        mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications/verify", TEST_GROUP_ID)
                        .param("uuids", leafUuid.toString()))
                .andExpect(status().isOk());
    }

    @Test
    void testSearchModificationInfos() throws Exception {
        // Substation Modification ID : s1
        assertNotNull(network.getSubstation("s1"));
        SubstationModificationInfos substationModificationInfos = SubstationModificationInfos.builder()
                .equipmentId("s1")
                .equipmentName(AttributeModification.toAttributeModification("newSubstationName", OperationType.SET))
                .build();
        String substationModificationInfosJson = TestUtils.getJsonBody(substationModificationInfos, TEST_NETWORK_ID, null);
        MvcResult mvcResult1 = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(substationModificationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertApplicationStatusOK(mvcResult1);

        // Generator Creation ID : v2
        GeneratorCreationInfos generatorCreationInfos = ModificationCreation.getCreationGenerator("v2", "idGenerator1", "nameGenerator1", "1B", "v2load", "LOAD", "v1");
        String generatorCreationInfosJson = TestUtils.getJsonBody(generatorCreationInfos, TEST_NETWORK_ID, null);
        MvcResult mvcResult2 = runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(generatorCreationInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        assertNotNull(network.getGenerator("idGenerator1"));
        assertApplicationStatusOK(mvcResult2);

        // Load deletion ID : v5load
        EquipmentDeletionInfos equipmentDeletionInfos = EquipmentDeletionInfos.builder()
                .equipmentType(IdentifiableType.LOAD)
                .equipmentId("v5load")
                .build();
        String equipmentDeletionInfosJson = TestUtils.getJsonBody(equipmentDeletionInfos, TEST_NETWORK_ID, null);
        runRequestAsync(mockMvc, post(NETWORK_MODIFICATION_URI).content(equipmentDeletionInfosJson).contentType(MediaType.APPLICATION_JSON), status().isOk());
        MvcResult mvcModificationResult;
        Map<UUID, List<ModificationsSearchResult>> networkModificationsResult;
        List<ModificationsSearchResult> modificationsSearchResult;

        // search modifications by equipment id containing userInput "id"
        mvcModificationResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/indexation-infos?networkUuid={networkUuid}&userInput={userInput}",
                        TEST_NETWORK_ID, "id")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        networkModificationsResult = mapper.readValue(
                mvcModificationResult.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(1, networkModificationsResult.size());
        modificationsSearchResult = networkModificationsResult.get(TEST_GROUP_ID);
        assertEquals(1, modificationsSearchResult.size());
        assertEquals(4, modificationsSearchResult.getFirst().getImpactedEquipmentIds().size());
        assertEquals("GENERATOR_CREATION", modificationsSearchResult.getFirst().getMessageType());
        assertEquals("{\"equipmentId\":\"idGenerator1\"}", modificationsSearchResult.getFirst().getMessageValues());

        // search modifications by equipment id containing userInput "v"
        mvcModificationResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/indexation-infos?networkUuid={networkUuid}&userInput={userInput}",
                        TEST_NETWORK_ID, "load")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        networkModificationsResult = mapper.readValue(
                mvcModificationResult.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(1, networkModificationsResult.size());
        modificationsSearchResult = networkModificationsResult.get(TEST_GROUP_ID);
        assertEquals("EQUIPMENT_DELETION", modificationsSearchResult.getFirst().getMessageType());
        assertEquals("{\"equipmentId\":\"v5load\"}", modificationsSearchResult.getFirst().getMessageValues());

        // search modifications by equipment id containing userInput "s1"
        mvcModificationResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/indexation-infos?networkUuid={networkUuid}&userInput={userInput}",
                        TEST_NETWORK_ID, "s1")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        networkModificationsResult = mapper.readValue(
                mvcModificationResult.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(1, networkModificationsResult.size());
        modificationsSearchResult = networkModificationsResult.get(TEST_GROUP_ID);
        assertEquals("SUBSTATION_MODIFICATION", modificationsSearchResult.getFirst().getMessageType());
        assertEquals("{\"equipmentId\":\"s1\"}", modificationsSearchResult.getFirst().getMessageValues());

        // search modifications by non existing equipment Id "notFound"
        mvcModificationResult = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/indexation-infos?networkUuid={networkUuid}&userInput={userInput}",
                        TEST_NETWORK_ID, "notFound")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();
        networkModificationsResult = mapper.readValue(
                mvcModificationResult.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(0, networkModificationsResult.size());
    }

    @Test
    void testGetBusBarSectionsForNewCoupler() throws Exception {
        MvcResult result = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/busbar-sections-for-new-coupler")
                        .param("voltageLevelId", "VL1")
                        .param("busBarCount", Integer.toString(2))
                        .param("sectionCount", Integer.toString(3))
                )
                .andExpect(status().isOk())
                .andReturn();
        List<String> bbsIds = mapper.readValue(
                result.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(6, bbsIds.size());
        assertEquals("VL1_1_1", bbsIds.getFirst());
        assertEquals("VL1_2_3", bbsIds.getLast());

        result = mockMvc.perform(get(URI_NETWORK_MODIF_BASE + "/busbar-sections-for-new-coupler")
                        .param("voltageLevelId", "VL1")
                        .param("busBarCount", Integer.toString(2))
                        .param("sectionCount", Integer.toString(3))
                        .param("switchKindList", SwitchKind.BREAKER.toString())
                        .param("switchKindList", SwitchKind.DISCONNECTOR.toString())
                )
                .andExpect(status().isOk())
                .andReturn();

        bbsIds = mapper.readValue(
                result.getResponse().getContentAsString(),
                new TypeReference<>() {
                });
        assertEquals(6, bbsIds.size());
        assertEquals("VL1_1_1", bbsIds.getFirst());
        assertEquals("VL1_2_3", bbsIds.getLast());
    }

    /**
     * Creates ONE switch modification at the root of the given group and returns its UUID.
     */
    private UUID createOneRootSwitchModification(UUID groupId) throws Exception {
        EquipmentAttributeModificationInfos infos = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        String body = TestUtils.getJsonBody(infos, TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        runRequestAsync(mockMvc,
                post(URI_NETWORK_MODIF_BASE + "?groupUuid=" + groupId)
                        .content(body).contentType(MediaType.APPLICATION_JSON),
                status().isOk());
        List<UUID> roots = groupRootUuids(groupId);
        return roots.get(roots.size() - 1);
    }

    /** Standalone leaves (in a scratch group) to feed createComposite. */
    private List<UUID> createSwitchModificationUuids(int number) throws Exception {
        UUID scratch = UUID.randomUUID();
        List<UUID> uuids = new ArrayList<>();
        for (int i = 0; i < number; i++) {
            uuids.add(createOneRootSwitchModification(scratch));
        }
        return uuids;
    }

    /** POSTs a standalone composite from the given leaf UUIDs, returns the composite UUID. */
    private UUID createComposite(List<UUID> modificationUuids) throws Exception {
        MvcResult result = mockMvc.perform(
                        post("/v1/network-composite-modifications")
                                .content(mapper.writeValueAsString(modificationUuids))
                                .param("name", "composite name")
                                .param("rootNetworkTags", "PH1")
                                .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        return mapper.readValue(result.getResponse().getContentAsString(), new TypeReference<>() { });
    }

    /** Inserts a COPY of a standalone composite at the end of the group's root list. */
    private void insertCompositeIntoGroup(UUID groupId, UUID compositeUuid, String name) throws Exception {
        String body = TestUtils.getJsonBodyModificationCompositeInfos(
                List.of(new CompositeInfos(compositeUuid, name, false, "description")),
                TEST_NETWORK_ID, NetworkCreation.VARIANT_ID);
        runRequestAsync(mockMvc,
                put("/v1/network-composite-modifications/groups/" + groupId + "?action=INSERT")
                        .content(body).contentType(MediaType.APPLICATION_JSON),
                status().isOk());
    }

    private String assembleModificationsIntoComposite(List<UUID> modificationsUuids) throws Exception {
        MvcResult mvcResult = mockMvc.perform(post("/v1/network-composite-modifications/")
                        .content(mapper.writeValueAsString(modificationsUuids))
                        .header(HEADER_USER_ID, "user1")
                        .param("nodeContainerUuid", UUID.randomUUID().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk()).andReturn();
        return mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
    }

    private ModificationReferenceData shareCompositeIntoGroup(UUID groupUuid, String compositeUuid, String name) throws Exception {
        MvcResult mvcResult = mockMvc.perform(post("/v1/network-composite-modifications/" + compositeUuid + "/share")
                        .param("groupUuid", groupUuid.toString())
                        .param("name", name))
                .andExpect(status().isOk()).andReturn();
        return mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
    }

    /** Ordered root-level modification UUIDs of a group. */
    private List<UUID> groupRootUuids(UUID groupId) {
        return modificationRepository.getModifications(groupId, true)
                .stream().map(ModificationInfos::getUuid).collect(Collectors.toList());
    }

    /** Ordered sub-modification UUIDs stored inside a composite (its copied children). */
    private List<UUID> fetchCompositeSubUuids(UUID compositeUuid) throws Exception {
        MvcResult result = mockMvc.perform(
                        get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", compositeUuid))
                .andExpect(status().isOk()).andReturn();
        List<ModificationInfos> modifications =
                mapper.readValue(result.getResponse().getContentAsString(), new TypeReference<>() { });
        return modifications.stream().map(ModificationInfos::getUuid).collect(Collectors.toList());
    }

    /** Builds [C(C1,C2), D, B, E(E1,E2,E3)] at the root of the group, in that order. */
    private record Layout(UUID c, List<UUID> cSubs, UUID d, UUID b, UUID e, List<UUID> eSubs) { }

    private Layout buildCDBE(UUID groupId) throws Exception {
        insertCompositeIntoGroup(groupId, createComposite(createSwitchModificationUuids(2)), "C");
        UUID c = groupRootUuids(groupId).getFirst();
        List<UUID> cSubs = fetchCompositeSubUuids(c);              // [C1, C2]

        UUID d = createOneRootSwitchModification(groupId);
        UUID b = createOneRootSwitchModification(groupId);

        insertCompositeIntoGroup(groupId, createComposite(createSwitchModificationUuids(3)), "E");
        UUID e = groupRootUuids(groupId).get(3);
        List<UUID> eSubs = fetchCompositeSubUuids(e);              // [E1, E2, E3]

        assertEquals(List.of(c, d, b, e), groupRootUuids(groupId)); // sanity: initial order
        return new Layout(c, cSubs, d, b, e, eSubs);
    }

    @Test
    void testMoveCompositeAndSubModificationInSameGroup() throws Exception {
        Layout l = buildCDBE(TEST_GROUP_ID);
        UUID e1 = l.eSubs().get(0);
        UUID e2 = l.eSubs().get(1);
        UUID e3 = l.eSubs().get(2);

        List<ModificationMoveInfos> moveInfos = List.of(
                new ModificationMoveInfos(l.d(), null, null, null),
                new ModificationMoveInfos(e1, l.e(), null, null),
                new ModificationMoveInfos(l.c(), null, null, null));

        MvcResult res = runRequestAsync(mockMvc,
                put(moveUri(TEST_GROUP_ID))
                        .content(getJsonBodyMove(moveInfos, NetworkCreation.VARIANT_ID))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID),
                status().isOk());

        NetworkModificationsResult result =
                mapper.readValue(res.getResponse().getContentAsString(), new TypeReference<>() { });
        List<UUID> movedBlock = result.modificationUuids();

        // root = untouched [B, E] followed by the moved block, whatever its internal order
        List<UUID> expectedRoot = new ArrayList<>(List.of(l.b(), l.e()));
        expectedRoot.addAll(movedBlock);
        assertEquals(expectedRoot, groupRootUuids(TEST_GROUP_ID));

        // the moved block must be exactly the three selected items (order-independent)
        assertEquals(Set.of(l.c(), l.d(), e1), new HashSet<>(movedBlock));

        assertEquals(l.cSubs(), fetchCompositeSubUuids(l.c()));        // C1, C2 intact
        assertEquals(List.of(e2, e3), fetchCompositeSubUuids(l.e()));  // E lost only E1
    }

    @Test
    void testMoveCompositeAndSubModificationInterGroup() throws Exception {
        Layout l = buildCDBE(TEST_GROUP2_ID);
        UUID e1 = l.eSubs().get(0);
        UUID e2 = l.eSubs().get(1);
        UUID e3 = l.eSubs().get(2);

        List<ModificationMoveInfos> moveInfos = List.of(
                new ModificationMoveInfos(l.d(), null, null, null),
                new ModificationMoveInfos(e1, l.e(), null, null),
                new ModificationMoveInfos(l.c(), null, null, null));

        runRequestAsync(mockMvc,
                put(moveUri(TEST_GROUP_ID) + "?originGroupUuid=" + TEST_GROUP2_ID)
                        .content(getJsonBodyMove(moveInfos, NetworkCreation.VARIANT_ID))
                        .contentType(MediaType.APPLICATION_JSON)
                        .header(HEADER_USER_ID, TEST_USER_ID),
                status().isOk());

        // origin keeps B and E(E2,E3)
        assertEquals(List.of(l.b(), l.e()), groupRootUuids(TEST_GROUP2_ID));
        assertEquals(List.of(e2, e3), fetchCompositeSubUuids(l.e()));
        // destination receives C(intact), D, extracted E1
        assertEquals(l.cSubs(), fetchCompositeSubUuids(l.c()));
    }

    @Test
    void testGetReferences() throws Exception {
        // Create a non-reference modification: it must be ignored by getReferences
        List<ModificationInfos> switchModifications = createSomeSwitchModifications(TEST_GROUP_ID, 1);
        UUID nonReferenceModificationUuid = switchModifications.getFirst().getUuid();

        // Create a referenced modification, not owned by the tested group
        ModificationInfos referencedLoadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED);
        referencedLoadModificationInfo = modificationRepository.saveModifications(UUID.randomUUID(), List.of(ModificationEntity.fromDTO(referencedLoadModificationInfo))).getFirst();

        // Create an active reference to this modification
        ModificationInfos activeReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(false)
                .build();
        activeReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(activeReferenceInfo))).getFirst();

        // Create a stashed reference: it must also be ignored by getReferences
        ModificationInfos stashedReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(true)
                .build();
        stashedReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(stashedReferenceInfo))).getFirst();

        MvcResult mvcResult = mockMvc.perform(get("/v1/references")
                        .queryParam("uuids",
                                activeReferenceInfo.getUuid().toString(),
                                nonReferenceModificationUuid.toString(),
                                stashedReferenceInfo.getUuid().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        List<ModificationReferenceData> referencesData = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // both references share the same referencedLoadModificationInfo target, but are kept as distinct entries
        assertEquals(2, referencesData.size());
        assertTrue(referencesData.stream().noneMatch(r -> r.modificationUuid().equals(nonReferenceModificationUuid)));
        for (UUID referenceModificationUuid : List.of(activeReferenceInfo.getUuid(), stashedReferenceInfo.getUuid())) {
            ModificationReferenceData reference = referencesData.stream()
                    .filter(r -> r.modificationUuid().equals(referenceModificationUuid))
                    .findFirst().orElseThrow();
            assertEquals(referencedLoadModificationInfo.getUuid(), reference.referencedId());
            assertNull(reference.containerId());
        }
    }

    @Test
    void testModificationSharingLinkCreation() throws Exception {
        UUID sharedModificationUuid = createSomeSwitchModifications(TEST_GROUP2_ID, 1).getFirst().getUuid();
        ModificationInfos referenceInfo = ModificationReferenceInfos.builder()
            .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
            .referencedId(sharedModificationUuid)
            .stashed(false)
            .build();
        UUID referenceUuid = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(referenceInfo))).getFirst().getUuid();
        ModificationReferenceData modificationReferenceData = new ModificationReferenceData(referenceUuid, sharedModificationUuid, null);

        // Create
        mockMvc.perform(post("/v1/groups/sharing-links")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(mapper.writeValueAsString(List.of(TEST_GROUP_ID)))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());
        verify(notificationService, times(1)).emitSharingLinksChanged(SharingLinkAction.CREATE, TEST_GROUP_ID, List.of(modificationReferenceData), TEST_USER_ID);

        Mockito.clearInvocations(notificationService);
        // nothing is sent when no reference is involved
        mockMvc.perform(post("/v1/groups/sharing-links")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .content(mapper.writeValueAsString(List.of(TEST_GROUP2_ID)))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());
        verify(notificationService, never()).emitSharingLinksChanged(any(), any(), any(), any());

        // Recreate
        mockMvc.perform(post("/v1/groups/sharing-links")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .queryParam("recreate", "true")
                .content(mapper.writeValueAsString(List.of(TEST_GROUP_ID)))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());
        verify(notificationService, times(1)).emitSharingLinksChanged(SharingLinkAction.RECREATE, TEST_GROUP_ID, List.of(modificationReferenceData), TEST_USER_ID);

        Mockito.clearInvocations(notificationService);
        mockMvc.perform(post("/v1/groups/sharing-links")
                .header(HEADER_USER_ID, TEST_USER_ID)
                .queryParam("recreate", "true")
                .content(mapper.writeValueAsString(List.of(TEST_GROUP2_ID)))
                .contentType(MediaType.APPLICATION_JSON))
            .andExpect(status().isOk());
        verify(notificationService, never()).emitSharingLinksChanged(any(), any(), any(), any());
    }

    @Test
    void testGetReferencesWithSharedReference() throws Exception {
        // Two distinct modifications referencing the very same shared element: getReferences must return
        // both occurrences instead of collapsing them into a single entry (regression test)
        ModificationInfos referencedLoadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED);
        referencedLoadModificationInfo = modificationRepository.saveModifications(UUID.randomUUID(), List.of(ModificationEntity.fromDTO(referencedLoadModificationInfo))).getFirst();

        ModificationInfos firstReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(false)
                .build();
        firstReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(firstReferenceInfo))).getFirst();

        ModificationInfos secondReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(false)
                .build();
        secondReferenceInfo = modificationRepository.saveModifications(TEST_GROUP2_ID, List.of(ModificationEntity.fromDTO(secondReferenceInfo))).getFirst();

        MvcResult mvcResult = mockMvc.perform(get("/v1/references")
                        .queryParam("uuids",
                                firstReferenceInfo.getUuid().toString(),
                                secondReferenceInfo.getUuid().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        List<ModificationReferenceData> referencesData = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        assertEquals(2, referencesData.size());
        UUID sharedReferenceId = referencedLoadModificationInfo.getUuid();
        UUID firstReferenceUuid = firstReferenceInfo.getUuid();
        UUID secondReferenceUuid = secondReferenceInfo.getUuid();
        assertTrue(referencesData.stream().anyMatch(r -> r.modificationUuid().equals(firstReferenceUuid) && r.referencedId().equals(sharedReferenceId)));
        assertTrue(referencesData.stream().anyMatch(r -> r.modificationUuid().equals(secondReferenceUuid) && r.referencedId().equals(sharedReferenceId)));
    }

    @Test
    void testGetAllReferencesDataFromGroup() throws Exception {
        // Create a non-reference modification in the group: it must be ignored by getAllReferencesDataFromGroup
        createSomeSwitchModifications(TEST_GROUP_ID, 1);

        // Create a referenced modification, not owned by the tested group
        ModificationInfos referencedLoadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED);
        referencedLoadModificationInfo = modificationRepository.saveModifications(UUID.randomUUID(), List.of(ModificationEntity.fromDTO(referencedLoadModificationInfo))).getFirst();

        // Create an active reference in the tested group: it must be returned
        ModificationInfos activeReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(false)
                .build();
        activeReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(activeReferenceInfo))).getFirst();

        // Create a stashed reference in the tested group: it must also be returned, as its own entry
        ModificationInfos stashedReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(true)
                .build();
        stashedReferenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(stashedReferenceInfo))).getFirst();

        // Create an active reference in another group: it must not be returned for TEST_GROUP_ID
        ModificationInfos otherGroupReferencedLoadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoadOther", "nameLoadOther", "1.1", LoadType.UNDEFINED);
        otherGroupReferencedLoadModificationInfo = modificationRepository.saveModifications(
                UUID.randomUUID(),
                List.of(ModificationEntity.fromDTO(otherGroupReferencedLoadModificationInfo))
        ).getFirst();

        ModificationInfos otherGroupReferenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(otherGroupReferencedLoadModificationInfo.getUuid())
                .referencedInfos(otherGroupReferencedLoadModificationInfo)
                .stashed(false)
                .build();
        modificationRepository.saveModifications(TEST_GROUP2_ID, List.of(ModificationEntity.fromDTO(otherGroupReferenceInfo)));

        MvcResult mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/references", TEST_GROUP_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        List<ModificationReferenceData> referencesData = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });

        // both the active and the stashed reference of the tested group are returned, as distinct entries
        assertEquals(2, referencesData.size());
        for (UUID referenceModificationUuid : List.of(activeReferenceInfo.getUuid(), stashedReferenceInfo.getUuid())) {
            ModificationReferenceData reference = referencesData.stream()
                    .filter(r -> r.modificationUuid().equals(referenceModificationUuid))
                    .findFirst().orElseThrow();
            assertEquals(referencedLoadModificationInfo.getUuid(), reference.referencedId());
            assertNull(reference.containerId());
        }
        UUID otherGroupReferencedLoadModificationUuid = otherGroupReferencedLoadModificationInfo.getUuid();
        assertTrue(referencesData.stream().noneMatch(r -> r.referencedId().equals(otherGroupReferencedLoadModificationUuid)));
    }

    @ParameterizedTest
    @MethodSource("provideModificationInfos")
    void testGetStandaloneNetworkModificationShouldReturnExpected(ModificationInfos modificationInfos) throws Exception {
        ModificationInfos savedModification = modificationRepository.saveModifications(TEST_GROUP_ID,
                List.of(ModificationEntity.fromDTO(modificationInfos))).getFirst();

        MvcResult mvcResult = mockMvc.perform(get("/v1/network-modifications/standalone/{modificationUuid}", savedModification.getUuid())
                .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        AbstractModification actualModification = mapper.readValue(mvcResult.getResponse().getContentAsString(), AbstractModification.class);

        assertThat(actualModification).isEqualTo(modificationInfos.toModification());
    }

    @Test
    void testGetStandaloneNetworkModificationNotFound() throws Exception {
        UUID notFoundUuid = UUID.randomUUID();
        String expectedErrorMessage = String.format(MODIFICATION_NOT_FOUND.messageTemplate(), notFoundUuid);
        MvcResult mvcResult = mockMvc.perform(get("/v1/network-modifications/standalone/{modificationUuid}", notFoundUuid))
                .andExpect(status().isNotFound())
                .andReturn();

        assertThat(mvcResult.getResponse().getContentAsString()).contains(expectedErrorMessage);
    }

    @Test
    void testStandaloneNetworkModificationsShouldReturnExpected() throws Exception {
        EquipmentAttributeModificationInfos equipmentAttributeModification = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        LoadCreationInfos loadCreationModification = ModificationCreation.getCreationLoad(
                "v1",
                "idLoad",
                "nameLoad",
                "1.1",
                LoadType.UNDEFINED);
        List<ModificationInfos> savedModificationInfos = modificationRepository.saveModifications(TEST_GROUP_ID,
                List.of(ModificationEntity.fromDTO(equipmentAttributeModification), ModificationEntity.fromDTO(loadCreationModification)));

        MvcResult mvcResult = mockMvc.perform(get("/v1/network-modifications/standalone")
                        .param("uuids", savedModificationInfos.getFirst().getUuid().toString(), savedModificationInfos.getLast().getUuid().toString())
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        TypeReference<HashMap<UUID, AbstractModification>> typeRef = new TypeReference<HashMap<UUID, AbstractModification>>() { };
        HashMap<UUID, AbstractModification> actualModifications = mapper.readValue(mvcResult.getResponse().getContentAsString(), typeRef);
        assertThat(actualModifications).containsAllEntriesOf(savedModificationInfos.stream().collect(Collectors.toMap(ModificationInfos::getUuid, ModificationInfos::toModification)));
    }

    @Test
    void testStandaloneNetworkModificationsButNoErrorsWhenMissingModificationShouldReturnExpected() throws Exception {
        EquipmentAttributeModificationInfos equipmentAttributeModification = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        LoadCreationInfos loadCreationModification = ModificationCreation.getCreationLoad(
                "v1",
                "idLoad",
                "nameLoad",
                "1.1",
                LoadType.UNDEFINED);
        UUID nonExistentModificationUuid = UUID.randomUUID();
        List<ModificationInfos> savedModificationInfos = modificationRepository.saveModifications(TEST_GROUP_ID,
                List.of(ModificationEntity.fromDTO(equipmentAttributeModification), ModificationEntity.fromDTO(loadCreationModification)));

        MvcResult mvcResult = mockMvc.perform(get("/v1/network-modifications/standalone")
                        .param("uuids", savedModificationInfos.getFirst().getUuid().toString(), savedModificationInfos.getLast().getUuid().toString(), nonExistentModificationUuid.toString())
                        .param("errorOnModificationNotFound", "false")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpectAll(status().isOk(), content().contentType(MediaType.APPLICATION_JSON))
                .andReturn();

        TypeReference<HashMap<UUID, AbstractModification>> typeRef = new TypeReference<>() { };
        HashMap<UUID, AbstractModification> actualModifications = mapper.readValue(mvcResult.getResponse().getContentAsString(), typeRef);
        assertThat(actualModifications).containsAllEntriesOf(savedModificationInfos.stream().collect(Collectors.toMap(ModificationInfos::getUuid, ModificationInfos::toModification)))
                .doesNotContainKey(nonExistentModificationUuid);
    }

    @Test
    void testStandaloneNetworkModificationsNotFound() throws Exception {
        EquipmentAttributeModificationInfos equipmentAttributeModification = EquipmentAttributeModificationInfos.builder()
                .equipmentType(IdentifiableType.SWITCH)
                .equipmentAttributeName("open")
                .equipmentAttributeValue(true)
                .equipmentId("v1b1")
                .build();
        UUID nonExistentModificationUuid = UUID.randomUUID();
        List<ModificationInfos> savedModificationInfos = modificationRepository.saveModifications(TEST_GROUP_ID,
                List.of(ModificationEntity.fromDTO(equipmentAttributeModification)));
        String expectedErrorMessage = String.format("Some of these modifications %s were not found", List.of(savedModificationInfos.getFirst().getUuid(), nonExistentModificationUuid));

        MvcResult mvcResult = mockMvc.perform(get("/v1/network-modifications/standalone")
                        .param("uuids", savedModificationInfos.getFirst().getUuid().toString(), nonExistentModificationUuid.toString())
                        .param("errorOnModificationNotFound", "true")
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isNotFound())
                .andReturn();

        assertThat(mvcResult.getResponse().getContentAsString()).contains(expectedErrorMessage);
    }

    @Test
    void testGetModificationReferenceMetadata() throws Exception {
        // Create a referenced modification, not owned by the tested group
        ModificationInfos referencedLoadModificationInfo = ModificationCreation.getCreationLoad("v1", "idLoad", "nameLoad", "1.1", LoadType.UNDEFINED);
        referencedLoadModificationInfo = modificationRepository.saveModifications(UUID.randomUUID(), List.of(ModificationEntity.fromDTO(referencedLoadModificationInfo))).getFirst();

        ModificationInfos referenceInfo = ModificationReferenceInfos.builder()
                .referenceType(ModificationReferenceInfos.Type.ELEMENTARY)
                .referencedId(referencedLoadModificationInfo.getUuid())
                .referencedInfos(referencedLoadModificationInfo)
                .stashed(false)
                .build();
        referenceInfo = modificationRepository.saveModifications(TEST_GROUP_ID, List.of(ModificationEntity.fromDTO(referenceInfo))).getFirst();

        MvcResult mvcResult = mockMvc.perform(get("/v1/containers/{containerUuid}/network-modifications?onlyMetadata=true", TEST_GROUP_ID)
                        .contentType(MediaType.APPLICATION_JSON))
                .andExpect(status().isOk())
                .andReturn();

        List<ModificationInfos> modifications = mapper.readValue(mvcResult.getResponse().getContentAsString(), new TypeReference<>() { });
        assertEquals(1, modifications.size());
        assertInstanceOf(ModificationReferenceInfos.class, modifications.getFirst());
        ModificationReferenceInfos referenceMetadata = (ModificationReferenceInfos) modifications.getFirst();
        assertEquals(referenceInfo.getUuid(), referenceMetadata.getUuid());
        assertEquals(ModificationType.MODIFICATION_REFERENCE, referenceMetadata.getType());
        assertEquals(referencedLoadModificationInfo.getUuid(), referenceMetadata.getReferencedId());
        // the label of a reference is the one of the modification it points to
        assertEquals(ModificationType.LOAD_CREATION.name(), referenceMetadata.getMessageType());
        assertTrue(referenceMetadata.getMessageValues().contains("idLoad"));
    }
}
