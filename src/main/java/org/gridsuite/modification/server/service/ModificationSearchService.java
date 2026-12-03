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
import org.gridsuite.modification.search.SearchedModification;
import org.gridsuite.modification.server.dto.ModificationSearchInfos;
import org.gridsuite.modification.server.entities.ModificationEntity;
import org.gridsuite.modification.server.entities.ModificationSearchTargetEntity;
import org.gridsuite.modification.server.repositories.ModificationSearchTargetRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Service;
import org.springframework.util.CollectionUtils;

import java.util.*;
import java.util.stream.Collectors;

/**
 * Indexes the targets of the modifications at their creation, and searches modifications in this index.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Service
public class ModificationSearchService {
    private static final Logger LOGGER = LoggerFactory.getLogger(ModificationSearchService.class);

    private static final int BATCH_SIZE = 1000;

    private final ModificationSearchTargetRepository modificationSearchTargetRepository;
    private final FilterLoaderService filterLoaderService;

    public ModificationSearchService(ModificationSearchTargetRepository modificationSearchTargetRepository, FilterLoaderService filterLoaderService) {
        this.modificationSearchTargetRepository = modificationSearchTargetRepository;
        this.filterLoaderService = filterLoaderService;
    }

    public void index(List<ModificationEntity> entities, List<ModificationInfos> modifications) {
        List<ModificationSearchTargetEntity> targets = new ArrayList<>();
        for (int i = 0; i < modifications.size(); i++) {
            ModificationEntity entity = entities.get(i);
            ModificationInfos modification = modifications.get(i);
            try {
                modification.getTargetsStream().forEach(target -> targets.add(new ModificationSearchTargetEntity(entity, modification.getType(), target)));
            } catch (IllegalStateException | IllegalArgumentException e) {
                LOGGER.warn("Cannot index the modification {}: it will not be found by the searches", entity.getId(), e);
            }
        }
        modificationSearchTargetRepository.saveAll(targets);
    }

    public List<ModificationSearchResult> search(ModificationSearchInfos searchInfos) {
        if (CollectionUtils.isEmpty(searchInfos.modificationUuids()) || CollectionUtils.isEmpty(searchInfos.criteria())) {
            return List.of();
        }
        long start = System.nanoTime();
        List<UUID> modificationUuids = searchInfos.modificationUuids().stream().distinct().toList();
        Map<UUID, List<ModificationSearchTargetEntity.Row>> targets = Lists.partition(modificationUuids, BATCH_SIZE).stream()
            .flatMap(batch -> modificationSearchTargetRepository.findAllByModificationIdIn(batch).stream())
            .collect(Collectors.groupingBy(ModificationSearchTargetEntity.Row::modificationId));
        List<SearchedModification> modifications = modificationUuids.stream()
            .filter(targets::containsKey)
            .map(uuid -> new SearchedModification(uuid, targets.get(uuid).getFirst().modificationType(),
                targets.get(uuid).stream().map(ModificationSearchTargetEntity.Row::toTarget).toList()))
            .toList();
        long read = System.nanoTime();
        List<ModificationSearchResult> results = ModificationSearch.searchTargets(modifications, searchInfos.criteria(), filterLoaderService.getLoader());
        long searched = System.nanoTime();
        LOGGER.info("Searched {} criteria in {} modifications: {} results, index {} ms, search {} ms",
            searchInfos.criteria().size(), modificationUuids.size(), results.size(), (read - start) / 1_000_000, (searched - read) / 1_000_000);
        return results;
    }
}
