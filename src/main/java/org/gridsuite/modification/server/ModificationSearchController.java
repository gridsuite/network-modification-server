/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.responses.ApiResponse;
import io.swagger.v3.oas.annotations.tags.Tag;
import org.gridsuite.modification.search.ModificationSearchResult;
import org.gridsuite.modification.server.dto.ModificationSearchInfos;
import org.gridsuite.modification.server.service.ModificationSearchService;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

/**
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
@RestController
@RequestMapping(value = "/" + NetworkModificationApi.API_VERSION + "/network-modifications/search")
@Tag(name = "network-modification-server - search")
public class ModificationSearchController {

    private final ModificationSearchService modificationSearchService;

    public ModificationSearchController(ModificationSearchService modificationSearchService) {
        this.modificationSearchService = modificationSearchService;
    }

    @PostMapping(consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Find, among the given modifications, the ones changing some attributes of some equipments, from their content only: no network is involved")
    @ApiResponse(responseCode = "200", description = "The modifications matching or possibly matching the criteria, with what makes them match")
    @ApiResponse(responseCode = "400", description = "A filter of a criterion is missing or is not a naming filter")
    public ResponseEntity<List<ModificationSearchResult>> search(@RequestBody ModificationSearchInfos searchInfos) {
        return ResponseEntity.ok().body(modificationSearchService.search(searchInfos));
    }

    @ExceptionHandler(IllegalArgumentException.class)
    public ResponseEntity<String> handleIllegalArgument(IllegalArgumentException exception) {
        return ResponseEntity.badRequest().body(exception.getMessage());
    }
}
