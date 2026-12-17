/**
 * Copyright (c) 2025, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.responses.ApiResponse;
import io.swagger.v3.oas.annotations.responses.ApiResponses;
import io.swagger.v3.oas.annotations.tags.Tag;
import org.apache.http.HttpHost;
import org.elasticsearch.client.RestClient;
import org.gridsuite.modification.server.service.LineTypesCatalogService;
import org.gridsuite.modification.server.service.SupervisionService;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;
import org.springframework.web.multipart.MultipartFile;

import java.util.List;
import java.util.UUID;

/**
 * @author Kevin Le Saulnier <kevin.le-saulnier at rte-france.com>
 */
@RestController
@RequestMapping(value = "/" + NetworkModificationApi.API_VERSION + "/supervision")
@Tag(name = "network-modification-server - Supervision")
public class SupervisionController {
    private final SupervisionService supervisionService;

    private final LineTypesCatalogService lineTypesCatalogService;

    private final RestClient restClient;

    public SupervisionController(SupervisionService supervisionService, LineTypesCatalogService lineTypesCatalogService,
                                 RestClient restClient) {
        this.supervisionService = supervisionService;
        this.lineTypesCatalogService = lineTypesCatalogService;
        this.restClient = restClient;
    }

    @GetMapping(value = "/elasticsearch-host")
    @Operation(summary = "get the elasticsearch address")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "the elasticsearch address")})
    public ResponseEntity<String> getElasticsearchHost() {
        HttpHost httpHost = restClient.getNodes().get(0).getHost();
        String host = httpHost.getHostName()
            + ":"
            + httpHost.getPort();
        return ResponseEntity.ok().contentType(MediaType.TEXT_PLAIN).body(host);
    }

    @PostMapping(value = "/network-modifications/index")
    @Operation(summary = "Recreate modifications index")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "Elasticsearch modifications index recreated successfully"),
        @ApiResponse(responseCode = "500", description = "Failed to recreate Elasticsearch index")
    })
    public ResponseEntity<Void> recreateESIndex() {
        supervisionService.recreateIndex();
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/network-uuids")
    @Operation(summary = "get network uuids of all modifications")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "Indexed modifications count")})
    public ResponseEntity<List<UUID>> getAllNetworkUuids() {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(supervisionService.getNetworkUuids());
    }

    @PostMapping(value = "/network-modifications/reindex")
    @Operation(summary = "reindex all modifications with a specific networkUuid")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "Modifications have been reindexed")})
    public ResponseEntity<Void> reindexNetworkModifications(@RequestParam(name = "networkUuid") UUID networkUuid) {
        supervisionService.reindexByNetworkUuid(networkUuid);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/indexation-count")
    @Operation(summary = "get indexed modifications count")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "Indexed modifications count")})
    public ResponseEntity<String> getIndexedModificationsCount() {
        return ResponseEntity.ok().contentType(MediaType.TEXT_PLAIN).body(Long.toString(supervisionService.getIndexModificationsCount()));
    }

    @GetMapping(value = "/network-modifications/to-reindex-count")
    @Operation(summary = "get modifications to reindex count")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "Modifications to reindex count")})
    public ResponseEntity<String> getModificationsToReindexCount() {
        return ResponseEntity.ok().contentType(MediaType.TEXT_PLAIN).body(Long.toString(supervisionService.getModificationsToReindexCount()));
    }

    @GetMapping(value = "/network-modifications/index-name")
    @Operation(summary = "get the modifications index name")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "Modifications index name")})
    public ResponseEntity<String> getModificationsIndexName() {
        return ResponseEntity.ok().contentType(MediaType.TEXT_PLAIN).body(supervisionService.getModificationIndexName());
    }

    @PostMapping(value = "/network-modifications/catalog/line_types", consumes = MediaType.MULTIPART_FORM_DATA_VALUE)
    @Operation(summary = "Create or add a line types catalog")
    @ApiResponse(responseCode = "200", description = "The line types catalog is created or added")
    public ResponseEntity<Void> addLineTypes(@RequestParam("file") MultipartFile file) {
        lineTypesCatalogService.addLineTypes(file);
        return ResponseEntity.ok().build();
    }

    @DeleteMapping(value = "/network-modifications/catalog/line_types", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Delete line types catalog")
    @ApiResponse(responseCode = "200", description = "The line types catalog is deleted")
    public ResponseEntity<Void> deleteLineTypesCatalog() {
        lineTypesCatalogService.deleteLineTypesCatalog();
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/composite-sharing-links/groups", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the groups holding modification-references nested in composites")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The groups holding modification-references nested in composites")})
    public ResponseEntity<List<UUID>> getGroupsWithReferencesInComposites() {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(supervisionService.getGroupsWithReferencesInComposites());
    }

    @PostMapping(value = "/composite-sharing-links/recreate", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Recreate the sharing links of the groups holding modification-references nested in composites")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The groups whose sharing links recreation was asked")})
    public ResponseEntity<List<UUID>> recreateCompositeSharingLinks(@RequestHeader(NetworkModificationController.HEADER_USER_ID) String userId) {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(supervisionService.recreateCompositeSharingLinks(userId));
    }
}
