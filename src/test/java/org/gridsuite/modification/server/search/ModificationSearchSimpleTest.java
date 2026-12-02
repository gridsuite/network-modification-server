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
 * A small search, end to end, to follow with a debugger: the request goes through the controller, the service, the
 * repository and the search of the library; only the filter server is stubbed.
 *
 * <p>The data lies in {@code src/test/resources/search/simple}, to be edited at will:
 * <ul>
 *     <li>{@code modifications.json}: 10 modifications, each description telling the expected result</li>
 *     <li>{@code filters.json}: the filters the modifications use, as the filter server would return them</li>
 *     <li>{@code criteria.json}: the search criteria, for the 2 searched equipments</li>
 *     <li>{@code criteria-with-attributes.json}: the same criteria, limited to some attributes of these equipments</li>
 *     <li>{@code expected-results.json}, {@code expected-results-with-attributes.json}: the expected results of these
 *     criteria, a modification being given by its index in {@code modifications.json}</li>
 * </ul>
 *
 * <p>Useful breakpoints: {@code ModificationSearchController.search}, {@code ModificationSearchService.search},
 * {@code ModificationSearch.loadFilters}, {@code ModificationSearch.match}, and the {@code getTargetsStream} of a modification type.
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

    /**
     * An expected result, the modification being given by its index in modifications.json
     */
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
        // the filter server returns the requested filters among the ones of filters.json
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

    private void search(String criteriaFile, String expectedResultsFile) throws Exception {
        // save the modifications, as a study or the explorer would
        List<ModificationInfos> modifications = read("modifications.json", new TypeReference<>() { });
        List<UUID> uuids = networkModificationRepository.saveModificationInfos(UUID.randomUUID(), modifications, List.of()).stream()
            .map(ModificationInfos::getUuid)
            .toList();

        // search them for the equipments, and possibly for some of their attributes
        List<SearchCriterion> criteria = read(criteriaFile, new TypeReference<>() { });
        String response = mockMvc.perform(post("/v1/network-modifications/search")
                .contentType(MediaType.APPLICATION_JSON)
                .content(mapper.writeValueAsString(new ModificationSearchInfos(uuids, criteria))))
            .andExpect(status().isOk())
            .andReturn().getResponse().getContentAsString();
        List<ModificationSearchResult> results = mapper.readValue(response, new TypeReference<>() { });
        LOGGER.info("Search results:\n{}", mapper.writerWithDefaultPrettyPrinter().writeValueAsString(results));

        List<ModificationSearchResult> expectedResults = read(expectedResultsFile, new TypeReference<List<ExpectedResult>>() { }).stream()
            .map(expected -> new ModificationSearchResult(uuids.get(expected.modification()), expected.modificationType(), expected.matchType(),
                expected.equipmentIds(), expected.criteriaBasedFilterIds(), expected.equipmentTypes(), expected.attributes()))
            .toList();
        assertEquals(expectedResults, results);
    }
}
