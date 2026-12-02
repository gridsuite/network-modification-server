/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import org.gridsuite.modification.search.SearchCriterion;

import java.util.List;
import java.util.UUID;

/**
 * Searching modifications matching criteria: a modification is found when it matches any of them, see {@link SearchCriterion}.
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@Schema(description = "Search of modifications matching criteria")
public record ModificationSearchInfos(
    @Schema(description = "The modifications to search in: plain, composite, tabular or references") List<UUID> modificationUuids,
    @Schema(description = "The criteria, any of them to be matched") List<SearchCriterion> criteria) {
}
