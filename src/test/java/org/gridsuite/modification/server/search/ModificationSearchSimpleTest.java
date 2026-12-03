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
import org.gridsuite.filter.Filter;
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
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.autoconfigure.web.servlet.AutoConfigureMockMvc;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.MediaType;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.test.web.servlet.MockMvc;

import java.io.IOException;
import java.io.InputStream;
import java.util.*;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Searches the modifications of src/test/resources/search/simple, whose descriptions give the expected results.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@AutoConfigureMockMvc
@SpringBootTest
@ContextConfigurationWithTestChannel
@DisableElasticsearch
class ModificationSearchSimpleTest {
    private static final Logger LOGGER = LoggerFactory.getLogger(ModificationSearchSimpleTest.class);

    private static final String RESOURCES = "/search/simple/";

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

    private record ExpectedResult(int modification, ModificationType modificationType, ModificationMatchType matchType,
                                  Set<String> equipmentIds, Set<UUID> criteriaBasedFilterIds, Set<IdentifiableType> equipmentTypes, Set<String> attributes) {
    }

    private <T> T read(String file, TypeReference<T> type) throws IOException {
        try (InputStream inputStream = getClass().getResourceAsStream(RESOURCES + file)) {
            return mapper.readValue(inputStream, type);
        }
    }

    @BeforeEach
    void setUp() throws IOException {
        networkModificationRepository.deleteAll();
        Map<UUID, Filter> filters = read("filters.json", new TypeReference<>() { });
        when(filterService.getStandaloneFilters(anyList())).thenAnswer(invocation -> {
            List<UUID> filterUuids = invocation.getArgument(0);
            Map<UUID, Filter> found = new HashMap<>();
            filterUuids.stream().filter(filters::containsKey).forEach(filterUuid -> found.put(filterUuid, filters.get(filterUuid)));
            return found;
        });
    }

    @AfterEach
    void tearDown() {
        networkModificationRepository.deleteAll();
    }

    @Test
    void testSearch() throws Exception {
        search("criteria.json", "expected-results.json");
    }

    @Test
    void testSearchAttributes() throws Exception {
        search("criteria-with-attributes.json", "expected-results-with-attributes.json");
    }

    private List<ModificationSearchResult> search(List<UUID> uuids, List<SearchCriterion> criteria) throws Exception {
        String response = mockMvc.perform(post("/v1/network-modifications/search")
                .contentType(MediaType.APPLICATION_JSON)
                .content(mapper.writeValueAsString(new ModificationSearchInfos(uuids, criteria))))
            .andExpect(status().isOk())
            .andReturn().getResponse().getContentAsString();
        return mapper.readValue(response, new TypeReference<>() { });
    }

    private void search(String criteriaFile, String expectedResultsFile) throws Exception {
        List<ModificationInfos> modifications = read("modifications.json", new TypeReference<>() { });
        List<UUID> uuids = networkModificationRepository.saveModificationInfos(UUID.randomUUID(), modifications, List.of()).stream()
            .map(ModificationInfos::getUuid)
            .toList();

        List<SearchCriterion> criteria = read(criteriaFile, new TypeReference<>() { });
        List<ModificationSearchResult> results = search(uuids, criteria);
        LOGGER.info("Search results:\n{}", mapper.writerWithDefaultPrettyPrinter().writeValueAsString(results));

        List<ModificationSearchResult> expectedResults = read(expectedResultsFile, new TypeReference<List<ExpectedResult>>() { }).stream()
            .map(expected -> new ModificationSearchResult(uuids.get(expected.modification()), expected.modificationType(), expected.matchType(),
                expected.equipmentIds(), expected.criteriaBasedFilterIds(), expected.equipmentTypes(), expected.attributes()))
            .toList();
        assertEquals(expectedResults, results);
    }
}
