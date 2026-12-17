/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.responses.ApiResponse;
import io.swagger.v3.oas.annotations.responses.ApiResponses;
import io.swagger.v3.oas.annotations.tags.Tag;
import org.gridsuite.modification.server.dto.CompositeInfos;
import org.gridsuite.modification.server.dto.ModificationApplicationContext;
import org.gridsuite.modification.server.dto.ModificationReferenceData;
import org.gridsuite.modification.server.dto.NetworkModificationsResult;
import org.gridsuite.modification.server.service.NetworkModificationService;
import org.springframework.data.util.Pair;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.security.access.prepost.PreAuthorize;
import org.springframework.web.bind.annotation.*;

import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;

import static org.gridsuite.modification.server.utils.AuthenticationUtils.getUserId;

/**
 * @author Mathieu Deharbe <mathieu.deharbe at rte-france.com>
 */
@RestController
@RequestMapping(value = "/" + NetworkModificationApi.API_VERSION + "/network-composite-modifications")
@Tag(name = "network-modification-server - Composite modifications")
public class CompositeController {

    public enum CompositeModificationAction {
        SPLIT, // the network modifications contained into the composite modifications are extracted and inserted one by one
        INSERT // the composite modifications are fully inserted as composite modifications
    }

    private final NetworkModificationService networkModificationService;

    public CompositeController(NetworkModificationService networkModificationService) {
        this.networkModificationService = networkModificationService;
    }

    @PutMapping(value = "/groups/{groupUuid}", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Insert a list of composite network modifications passed in body at the end of a group")
    @ApiResponse(responseCode = "200", description = "The composite modification list has been added to the group.")
    @PreAuthorize("true")
    public CompletableFuture<ResponseEntity<NetworkModificationsResult>> insertCompositeModifications(
            @Parameter(description = "updated group UUID, where modifications are inserted") @PathVariable("groupUuid") UUID targetGroupUuid,
            @Parameter(description = "Insertion method", required = true) @RequestParam(value = "action") CompositeModificationAction action,
            @RequestBody Pair<List<CompositeInfos>, List<ModificationApplicationContext>> modificationContextInfos) {
        return switch (action) {
            case SPLIT -> networkModificationService.splitCompositeModifications(
                            targetGroupUuid,
                            modificationContextInfos
                    ).thenApply(ResponseEntity.ok()::body);
            case INSERT -> networkModificationService.insertCompositeModifications(
                            targetGroupUuid,
                            modificationContextInfos
                    ).thenApply(ResponseEntity.ok()::body);
        };
    }

    @PostMapping(value = "/", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Assemble some network modifications into a new composite modification")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The composite modification has been created")})
    @PreAuthorize("@modificationAuthorizationService.canWriteParentComposites(#assembledModificationsUuids)")
    public ResponseEntity<UUID> createCompositeModificationByAssembling(
            @RequestBody List<UUID> assembledModificationsUuids) {
        return ResponseEntity.ok().body(
                networkModificationService.createCompositeModificationByAssembling(assembledModificationsUuids, getUserId())
        );
    }

    @PostMapping(value = "", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Create a network composite modification")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The composite modification has been created")})
    @PreAuthorize("true")
    public ResponseEntity<UUID> createCompositeModificationByCopying(@Parameter(description = "Composite modifications name", required = true) @RequestParam("name") String name,
                                                                     @Parameter(description = "Root network tags of the study the copies come from")
                                                                     @RequestParam("rootNetworkTags") List<String> rootNetworkTags,
                                                                     @Parameter(description = "Description of the composite modification")
                                                                     @RequestParam(value = "description", required = false) String description,
                                                                     @RequestBody List<UUID> modificationUuids) {
        return ResponseEntity.ok().body(networkModificationService.createCompositeModificationByCopying(name, modificationUuids, rootNetworkTags, description));
    }

    @PostMapping(value = "/{uuid}/share", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Extract a composite modification from its container, replacing it by a reference to it")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The reference left in place of the composite modification")})
    @PreAuthorize("true")
    public ResponseEntity<ModificationReferenceData> shareCompositeModification(
            @PathVariable("uuid") UUID compositeModificationUuid,
            @Parameter(description = "Group owning the composite modification", required = true) @RequestParam("groupUuid") UUID groupUuid,
            @Parameter(description = "New name of the shared composite modification") @RequestParam(value = "name", required = false) String name,
            @Parameter(description = "New description of the shared composite modification") @RequestBody(required = false) String description) {
        return ResponseEntity.ok().body(networkModificationService.shareCompositeModification(groupUuid, compositeModificationUuid, name, description));
    }

    @GetMapping(value = "/children-uuids", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Recursively expand a list of modification UUIDs with composites and their content UUIDs")
    @ApiResponse(responseCode = "200", description = "The full set of leaf modification UUIDs")
    @PreAuthorize("true")
    public ResponseEntity<List<UUID>> getAllChildrenUuids(@Parameter(description = "Modification UUIDs to expand") @RequestParam("uuids") List<UUID> compositesModificationUuids) {
        return ResponseEntity.ok().body(networkModificationService.getAllChildrenUuids(compositesModificationUuids));
    }

    @PostMapping(value = "/duplication", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Duplicate some composite modifications")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The duplicated modifications uuids mapped with their source uuid")})
    @PreAuthorize("true")
    public ResponseEntity<Map<UUID, UUID>> duplicateCompositeModifications(
            @Parameter(description = "source modifications uuids to duplicate, mapped with the name of their duplicate (null to keep the source name)")
            @RequestBody Map<UUID, String> modificationNamesByOriginalUuid) {
        return ResponseEntity.ok().body(networkModificationService.duplicateCompositeModifications(modificationNamesByOriginalUuid));
    }

    /**
     * @return modification uuid -> uuid of the composite currently containing it; modifications sitting directly
     * under a group (or not found) have no entry, letting the caller resolve the ambiguous case (unlike
     * network-modification-server's /network-modifications/references, this works for any modification, not just references)
     */
    @GetMapping(value = "/parent-composites", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "For each given network modification, find the composite currently containing it")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The parent composites were returned")})
    @PreAuthorize("true")
    public ResponseEntity<Map<UUID, UUID>> getParentCompositeModifications(
            @Parameter(description = "Network modification UUIDs") @RequestParam("uuids") List<UUID> networkModificationUuids) {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON)
                .body(networkModificationService.getParentCompositeModifications(networkModificationUuids));
    }

    @PutMapping(value = "/{uuid}/replace", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Replaces all the network modifications inside a network composite modification")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The composite modification has been updated")})
    @PreAuthorize("@modificationAuthorizationService.canWriteModifications(#compositeModificationUuid)")
    public ResponseEntity<Void> replaceCompositeModification(@PathVariable("uuid") UUID compositeModificationUuid,
                                                            @Parameter(description = "New composite name") @RequestParam(value = "name") String name,
                                                            @Parameter(description = "New composite description") @RequestParam(value = "description", required = false) String description,
                                                            @RequestBody List<UUID> modificationUuids) {
        networkModificationService.replaceCompositeModification(compositeModificationUuid, name, description, modificationUuids, getUserId());
        return ResponseEntity.ok().build();
    }
}
