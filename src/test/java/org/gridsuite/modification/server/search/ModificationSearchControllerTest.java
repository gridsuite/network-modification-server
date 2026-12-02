/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.search;

import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.network.store.client.NetworkStoreService;
import org.gridsuite.filter.ExpertFilter;
import org.gridsuite.filter.Filter;
import org.gridsuite.filter.IdentifierListFilter;
import org.gridsuite.filter.rule.StringExpertRule;
import org.gridsuite.filter.utils.EquipmentType;
import org.gridsuite.filter.utils.expertfilter.FieldType;
import org.gridsuite.filter.utils.expertfilter.OperatorType;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.search.ModificationMatchType;
import org.gridsuite.modification.search.ModificationSearchResult;
import org.gridsuite.modification.search.SearchCriterion;
import org.gridsuite.modification.server.ContextConfigurationWithTestChannel;
import org.gridsuite.modification.server.dto.ModificationSearchInfos;
import org.gridsuite.modification.server.repositories.NetworkModificationRepository;
import org.gridsuite.modification.server.service.DirectoryService;
import org.gridsuite.modification.server.service.FilterService;
import org.gridsuite.modification.server.service.ReportService;
import org.gridsuite.modification.server.utils.elasticsearch.DisableElasticsearch;
import org.junit.jupiter.api.*;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.autoconfigure.web.servlet.AutoConfigureMockMvc;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.MediaType;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.test.web.servlet.MockMvc;

import java.util.*;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.gridsuite.modification.server.search.ModificationSearchDataset.CRITERIA_FILTER;
import static org.gridsuite.modification.server.search.ModificationSearchDataset.ID_LIST_FILTER;
import static org.gridsuite.modification.server.search.ModificationSearchDataset.LOAD_CRITERIA_FILTER;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Searching the modifications of {@link ModificationSearchDataset} for equipments.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@AutoConfigureMockMvc
@SpringBootTest
@ContextConfigurationWithTestChannel
@DisableElasticsearch
@TestInstance(TestInstance.Lifecycle.PER_CLASS)
@Tag("IntegrationTest")
class ModificationSearchControllerTest {
    private static final String URI_SEARCH = "/v1/network-modifications/search";

    @Autowired
    private MockMvc mockMvc;

    @Autowired
    private ObjectMapper mapper;

    @Autowired
    private NetworkModificationRepository networkModificationRepository;

    @MockitoBean
    private NetworkStoreService networkStoreService;

    @MockitoBean
    private ReportService reportService;

    @MockitoBean
    private DirectoryService directoryService;

    @MockitoBean
    private FilterService filterService;

    /**
     * The saved root modifications, in the order of the dataset
     */
    private List<ModificationInfos> modifications;

    private List<UUID> modificationUuids;

    @BeforeAll
    void saveDataset() throws Exception {
        networkModificationRepository.deleteAll();
        modifications = networkModificationRepository.saveModificationInfos(UUID.randomUUID(), ModificationSearchDataset.read(mapper), List.of());
        modificationUuids = modifications.stream().map(ModificationInfos::getUuid).toList();
    }

    @AfterAll
    void deleteDataset() {
        networkModificationRepository.deleteAll();
    }

    @BeforeEach
    void setUp() {
        Map<UUID, Filter> filters = Map.of(
            ID_LIST_FILTER, new IdentifierListFilter(EquipmentType.GENERATOR, new HashSet<>(IntStream.range(0, 10).mapToObj(i -> "GEN_F_" + i).toList())),
            CRITERIA_FILTER, new ExpertFilter(EquipmentType.GENERATOR, new StringExpertRule(FieldType.ID, OperatorType.BEGINS_WITH, "GEN", null)),
            LOAD_CRITERIA_FILTER, new ExpertFilter(EquipmentType.LOAD, new StringExpertRule(FieldType.ID, OperatorType.BEGINS_WITH, "LOAD", null)));
        when(filterService.getStandaloneFilters(anyList())).thenAnswer(invocation -> {
            List<UUID> filterUuids = invocation.getArgument(0);
            Map<UUID, Filter> found = new HashMap<>();
            filterUuids.stream().filter(filters::containsKey).forEach(filterUuid -> found.put(filterUuid, filters.get(filterUuid)));
            return found;
        });
    }

    private static SearchCriterion criterion(IdentifiableType type, Collection<String> ids, String... attributes) {
        return new SearchCriterion(type, Set.copyOf(ids), Set.of(), Set.of(attributes));
    }

    private List<ModificationSearchResult> search(List<UUID> uuids, SearchCriterion... criteria) throws Exception {
        String response = mockMvc.perform(post(URI_SEARCH)
                .contentType(MediaType.APPLICATION_JSON)
                .content(mapper.writeValueAsString(new ModificationSearchInfos(uuids, List.of(criteria)))))
            .andExpect(status().isOk())
            .andReturn().getResponse().getContentAsString();
        return mapper.readValue(response, new TypeReference<>() { });
    }

    /**
     * @return the uuid of the first root modification of the dataset of that type whose targets hold that id
     */
    private UUID uuidOf(ModificationType type, String equipmentId) {
        return modifications.stream()
            .filter(modification -> modification.getType() == type)
            .filter(modification -> hasTarget(modification, equipmentId))
            .findFirst().orElseThrow().getUuid();
    }

    private boolean hasTarget(ModificationInfos modification, String equipmentId) {
        // the saved infos of a tabular or a composite do not hold their content, it is read from the dataset position
        ModificationInfos content = datasetContentOf(modification);
        return content.getTargetsStream().anyMatch(target -> target instanceof org.gridsuite.modification.search.ModificationTarget.Equipment equipment
            && equipment.id().equals(equipmentId));
    }

    private List<ModificationInfos> dataset;

    private ModificationInfos datasetContentOf(ModificationInfos savedModification) {
        if (dataset == null) {
            dataset = ModificationSearchDataset.generate();
        }
        return dataset.get(modificationUuids.indexOf(savedModification.getUuid()));
    }

    private static ModificationSearchResult direct(UUID uuid, ModificationType type, String... equipmentIds) {
        return new ModificationSearchResult(uuid, type, ModificationMatchType.DIRECT, Set.of(equipmentIds), Set.of(), Set.of(), Set.of());
    }

    private ModificationSearchResult potential(ModificationType type, UUID uuid, Set<UUID> filterIds, String attribute) {
        return new ModificationSearchResult(uuid, type, ModificationMatchType.POTENTIAL, Set.of(), filterIds, Set.of(IdentifiableType.GENERATOR), Set.of(attribute));
    }

    private ModificationSearchResult groovyScript() {
        return new ModificationSearchResult(uuidOfType(ModificationType.GROOVY_SCRIPT), ModificationType.GROOVY_SCRIPT,
            ModificationMatchType.NOT_EVALUABLE, Set.of(), Set.of(), Set.of(), Set.of());
    }

    private UUID uuidOfType(ModificationType type) {
        return modifications.stream().filter(modification -> modification.getType() == type).findFirst().orElseThrow().getUuid();
    }

    @Test
    void testSearchAListOfLinesAndTransformersInAllModifications() throws Exception {
        List<String> searchedIds = List.of("LINE_M_00010", "LINE_M_03999", "TWT_M_01234", "LINE_TAB_2_00777", "LINE_TAB_2_00001",
            "TWT_TAB_0_00999", "LINE_C_00500", "TWT_C_00042", "LINE_CO_3_00002", "LINE_D_00050", "LINE_OS_00099", "UNKNOWN");

        List<ModificationSearchResult> results = search(modificationUuids,
            criterion(IdentifiableType.LINE, searchedIds.stream().filter(id -> id.startsWith("LINE")).toList()),
            criterion(IdentifiableType.TWO_WINDINGS_TRANSFORMER, searchedIds.stream().filter(id -> !id.startsWith("LINE")).toList()));

        assertEquals(List.of(
                direct(uuidOf(ModificationType.LINE_MODIFICATION, "LINE_M_00010"), ModificationType.LINE_MODIFICATION, "LINE_M_00010"),
                direct(uuidOf(ModificationType.LINE_MODIFICATION, "LINE_M_03999"), ModificationType.LINE_MODIFICATION, "LINE_M_03999"),
                direct(uuidOf(ModificationType.TWO_WINDINGS_TRANSFORMER_MODIFICATION, "TWT_M_01234"), ModificationType.TWO_WINDINGS_TRANSFORMER_MODIFICATION, "TWT_M_01234"),
                direct(uuidOf(ModificationType.TABULAR_MODIFICATION, "LINE_TAB_2_00777"), ModificationType.TABULAR_MODIFICATION, "LINE_TAB_2_00777", "LINE_TAB_2_00001"),
                direct(uuidOf(ModificationType.TABULAR_MODIFICATION, "TWT_TAB_0_00999"), ModificationType.TABULAR_MODIFICATION, "TWT_TAB_0_00999"),
                direct(uuidOf(ModificationType.LINE_CREATION, "LINE_C_00500"), ModificationType.LINE_CREATION, "LINE_C_00500"),
                direct(uuidOf(ModificationType.TWO_WINDINGS_TRANSFORMER_CREATION, "TWT_C_00042"), ModificationType.TWO_WINDINGS_TRANSFORMER_CREATION, "TWT_C_00042"),
                direct(uuidOf(ModificationType.COMPOSITE_MODIFICATION, "LINE_CO_3_00002"), ModificationType.COMPOSITE_MODIFICATION, "LINE_CO_3_00002"),
                direct(uuidOf(ModificationType.EQUIPMENT_DELETION, "LINE_D_00050"), ModificationType.EQUIPMENT_DELETION, "LINE_D_00050"),
                direct(uuidOf(ModificationType.OPERATING_STATUS_MODIFICATION, "LINE_OS_00099"), ModificationType.OPERATING_STATUS_MODIFICATION, "LINE_OS_00099"),
                groovyScript()),
            results);
    }

    @Test
    void testSearchManyEquipmentsAndAttributes() throws Exception {
        // every standalone line modification and every line of the tabulars: all of them change x, only the standalone ones the limits
        List<String> searched = new ArrayList<>();
        IntStream.range(0, 4000).forEach(i -> searched.add(String.format("LINE_M_%05d", i)));
        IntStream.range(0, 4).forEach(t -> IntStream.range(0, 1500).forEach(i -> searched.add(String.format("LINE_TAB_%d_%05d", t, i))));

        assertEquals(4000 + 4 + 1, search(modificationUuids, criterion(IdentifiableType.LINE, searched, "x")).size());
        assertEquals(4000 + 1, search(modificationUuids, criterion(IdentifiableType.LINE, searched, "operationalLimitsGroups", "properties")).size());
    }

    @Test
    void testSearchManyEquipments() throws Exception {
        // every other standalone line modification and every line of the tabulars
        List<String> searched = new ArrayList<>();
        IntStream.range(0, 4000).filter(i -> i % 2 == 0).forEach(i -> searched.add(String.format("LINE_M_%05d", i)));
        IntStream.range(0, 4).forEach(t -> IntStream.range(0, 1500).forEach(i -> searched.add(String.format("LINE_TAB_%d_%05d", t, i))));

        List<ModificationSearchResult> results = search(modificationUuids, criterion(IdentifiableType.LINE, searched));

        assertEquals(2000 + 4 + 1, results.size());
        assertEquals(4 * 1500, results.stream().filter(result -> result.modificationType() == ModificationType.TABULAR_MODIFICATION)
            .mapToInt(result -> result.equipmentIds().size()).sum());
    }

    @Test
    void testSearchInPartOfTheModifications() throws Exception {
        // only the first 100 line modifications
        List<ModificationSearchResult> results = search(modificationUuids.subList(0, 100),
            criterion(IdentifiableType.LINE, List.of("LINE_M_00050", "LINE_M_00500")));
        assertEquals(List.of(direct(modificationUuids.get(50), ModificationType.LINE_MODIFICATION, "LINE_M_00050")), results);
    }

    @Test
    void testSearchNothing() throws Exception {
        assertTrue(search(modificationUuids).isEmpty());
        assertTrue(search(List.of(), criterion(IdentifiableType.LINE, List.of("LINE_M_00050"))).isEmpty());
        assertTrue(search(List.of(UUID.randomUUID()), criterion(IdentifiableType.LINE, List.of("LINE_M_00050"))).isEmpty());

        // the type of the equipments is required
        mockMvc.perform(post(URI_SEARCH)
                .contentType(MediaType.APPLICATION_JSON)
                .content("{\"modificationUuids\": [\"" + modificationUuids.getFirst() + "\"], \"criteria\": [{\"equipmentIds\": [\"LINE_M_00000\"]}]}"))
            .andExpect(status().isBadRequest());
    }

    @Test
    void testSearchAttributesOnly() throws Exception {
        // the reactance of any line: every line modification and tabular, the composites holding lines, the creations and deletions of lines
        Map<ModificationType, Long> countsByType = search(modificationUuids, criterion(IdentifiableType.LINE, List.of(), "x")).stream()
            .collect(Collectors.groupingBy(ModificationSearchResult::modificationType, TreeMap::new, Collectors.counting()));
        assertEquals(Map.of(ModificationType.LINE_MODIFICATION, 4000L, ModificationType.TABULAR_MODIFICATION, 4L, ModificationType.COMPOSITE_MODIFICATION, 20L,
                ModificationType.LINE_CREATION, 1000L, ModificationType.EQUIPMENT_DELETION, 100L, ModificationType.GROOVY_SCRIPT, 1L),
            countsByType);

        // the active power set point of any generator: through filters too
        Map<ModificationType, Long> generatorCountsByType = search(modificationUuids, criterion(IdentifiableType.GENERATOR, List.of(), "targetP")).stream()
            .collect(Collectors.groupingBy(ModificationSearchResult::modificationType, TreeMap::new, Collectors.counting()));
        assertEquals(Map.of(ModificationType.GENERATOR_MODIFICATION, 400L, ModificationType.COMPOSITE_MODIFICATION, 20L, ModificationType.MODIFICATION_BY_ASSIGNMENT, 2L,
                ModificationType.GENERATOR_SCALING, 1L, ModificationType.GENERATION_DISPATCH, 1L, ModificationType.GROOVY_SCRIPT, 1L),
            generatorCountsByType);
    }

    @Test
    void testSearchNamingFilter() throws Exception {
        // the active power set point of the generators of a naming filter, GEN_F_0 to GEN_F_9
        List<ModificationInfos> assignments = modifications.stream().filter(m -> m.getType() == ModificationType.MODIFICATION_BY_ASSIGNMENT).toList();
        assertEquals(List.of(
                new ModificationSearchResult(assignments.get(0).getUuid(), ModificationType.MODIFICATION_BY_ASSIGNMENT, ModificationMatchType.DIRECT,
                    new HashSet<>(IntStream.range(0, 10).mapToObj(i -> "GEN_F_" + i).toList()), Set.of(), Set.of(), Set.of("targetP")),
                potential(ModificationType.MODIFICATION_BY_ASSIGNMENT, assignments.get(1).getUuid(), Set.of(CRITERIA_FILTER), "targetP"),
                potential(ModificationType.GENERATOR_SCALING, uuidOfType(ModificationType.GENERATOR_SCALING), Set.of(CRITERIA_FILTER), "targetP"),
                potential(ModificationType.GENERATION_DISPATCH, uuidOfType(ModificationType.GENERATION_DISPATCH), Set.of(), "targetP"),
                groovyScript()),
            search(modificationUuids, new SearchCriterion(IdentifiableType.GENERATOR, Set.of(), Set.of(ID_LIST_FILTER), Set.of("targetP"))));

        // a filter on criteria cannot be searched for without a network
        mockMvc.perform(post(URI_SEARCH)
                .contentType(MediaType.APPLICATION_JSON)
                .content(mapper.writeValueAsString(new ModificationSearchInfos(modificationUuids,
                    List.of(new SearchCriterion(IdentifiableType.GENERATOR, Set.of(), Set.of(CRITERIA_FILTER), Set.of()))))))
            .andExpect(status().isBadRequest());
    }
}
