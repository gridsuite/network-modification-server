/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import com.google.common.collect.Lists;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.search.ModificationSearch;
import org.gridsuite.modification.search.ModificationSearchResult;
import org.gridsuite.modification.server.dto.ModificationSearchInfos;
import org.gridsuite.modification.server.repositories.NetworkModificationRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.stereotype.Service;
import org.springframework.util.CollectionUtils;

import java.util.*;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * Searches modifications for what they act on, from their content only: see {@link ModificationSearch}.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Service
public class ModificationSearchService {
    private static final Logger LOGGER = LoggerFactory.getLogger(ModificationSearchService.class);

    private final NetworkModificationRepository networkModificationRepository;
    private final FilterLoaderService filterLoaderService;
    private final int loadingBatchSize;

    public ModificationSearchService(NetworkModificationRepository networkModificationRepository,
                                     FilterLoaderService filterLoaderService,
                                     @Value("${modification-search.loading-batch-size:1000}") int loadingBatchSize) {
        this.networkModificationRepository = networkModificationRepository;
        this.filterLoaderService = filterLoaderService;
        this.loadingBatchSize = loadingBatchSize;
    }

    /**
     * @return the given modifications matching or possibly matching at least one of the criteria, in the given order,
     * the modifications not found being left out
     */
    public List<ModificationSearchResult> search(ModificationSearchInfos searchInfos) {
        if (CollectionUtils.isEmpty(searchInfos.modificationUuids()) || CollectionUtils.isEmpty(searchInfos.criteria())) {
            return List.of();
        }
        long start = System.nanoTime();
        List<ModificationInfos> modifications = loadModifications(searchInfos.modificationUuids());
        long loaded = System.nanoTime();
        List<ModificationSearchResult> results = ModificationSearch.search(modifications, searchInfos.criteria(), filterLoaderService.getLoader());
        long searched = System.nanoTime();
        LOGGER.info("Searched {} criteria in {} modifications: {} results, loading {} ms, search {} ms",
            searchInfos.criteria().size(), modifications.size(), results.size(),
            (loaded - start) / 1_000_000, (searched - loaded) / 1_000_000);
        return results;
    }

    /**
     * @return the modifications with their full content, by batches to bound the size of the queries, in the given order
     */
    private List<ModificationInfos> loadModifications(List<UUID> modificationUuids) {
        List<UUID> distinctUuids = modificationUuids.stream().distinct().toList();
        Map<UUID, ModificationInfos> modificationsById = Lists.partition(distinctUuids, loadingBatchSize).stream()
            .flatMap(batch -> networkModificationRepository.getStandaloneModificationsInfos(batch, false).stream())
            .collect(Collectors.toMap(ModificationInfos::getUuid, Function.identity()));
        return distinctUuids.stream().map(modificationsById::get).filter(Objects::nonNull).toList();
    }
}
