/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import org.gridsuite.modification.search.ModificationSearch;
import org.gridsuite.modification.search.ModificationSearchResult;
import org.gridsuite.modification.search.SearchedModification;
import org.gridsuite.modification.server.dto.ModificationSearchInfos;
import org.gridsuite.modification.server.repositories.ModificationSearchIndex;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Service;
import org.springframework.util.CollectionUtils;

import java.util.*;

/**
 * Searches modifications in the index of what they act on.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Service
public class ModificationSearchService {
    private static final Logger LOGGER = LoggerFactory.getLogger(ModificationSearchService.class);

    private final ModificationSearchIndex modificationSearchIndex;
    private final FilterLoaderService filterLoaderService;

    public ModificationSearchService(ModificationSearchIndex modificationSearchIndex, FilterLoaderService filterLoaderService) {
        this.modificationSearchIndex = modificationSearchIndex;
        this.filterLoaderService = filterLoaderService;
    }

    public List<ModificationSearchResult> search(ModificationSearchInfos searchInfos) {
        if (CollectionUtils.isEmpty(searchInfos.modificationUuids()) || CollectionUtils.isEmpty(searchInfos.criteria())) {
            return List.of();
        }
        long start = System.nanoTime();
        List<UUID> modificationUuids = searchInfos.modificationUuids().stream().distinct().toList();
        Map<UUID, SearchedModification> targets = modificationSearchIndex.findTargets(modificationUuids);
        List<SearchedModification> modifications = modificationUuids.stream().map(targets::get).filter(Objects::nonNull).toList();
        long read = System.nanoTime();
        List<ModificationSearchResult> results = ModificationSearch.searchTargets(modifications, searchInfos.criteria(), filterLoaderService.getLoader());
        long searched = System.nanoTime();
        LOGGER.info("Searched {} criteria in {} modifications: {} results, index {} ms, search {} ms",
            searchInfos.criteria().size(), modificationUuids.size(), results.size(), (read - start) / 1_000_000, (searched - read) / 1_000_000);
        return results;
    }
}
