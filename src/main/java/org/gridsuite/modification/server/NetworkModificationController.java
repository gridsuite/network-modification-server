/**
 * Copyright (c) 2026, RTE (http://www.rte-france.com)
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server;

import com.powsybl.iidm.network.SwitchKind;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.responses.ApiResponse;
import io.swagger.v3.oas.annotations.responses.ApiResponses;
import io.swagger.v3.oas.annotations.tags.Tag;
import org.gridsuite.modification.dto.ModificationInfos;
import org.gridsuite.modification.modifications.AbstractModification;
import org.gridsuite.modification.server.dto.*;
import org.gridsuite.modification.server.dto.catalog.LineTypeInfos;
import org.gridsuite.modification.server.service.LineTypesCatalogService;
import org.gridsuite.modification.server.service.ModificationPermissionService;
import org.gridsuite.modification.server.service.NetworkModificationService;
import org.springframework.data.util.Pair;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.*;
import java.util.concurrent.CompletableFuture;

/**
 * @author Franck Lecuyer <franck.lecuyer at rte-france.com>
 */
@RestController
@RequestMapping(value = "/" + NetworkModificationApi.API_VERSION + "/")
@Tag(name = "network-modification-server")
public class NetworkModificationController {
    public static final String HEADER_USER_ID = "userId";

    private final NetworkModificationService networkModificationService;

    private final LineTypesCatalogService lineTypesCatalogService;

    private final ModificationPermissionService modificationPermissionService;

    public NetworkModificationController(NetworkModificationService networkModificationService,
                                         LineTypesCatalogService lineTypesCatalogService,
                                         ModificationPermissionService modificationPermissionService) {
        this.networkModificationService = networkModificationService;
        this.lineTypesCatalogService = lineTypesCatalogService;
        this.modificationPermissionService = modificationPermissionService;
    }

    @GetMapping(value = "/containers/{containerUuid}/network-modifications", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the modifications of a container (group or composite)")
    @ApiResponse(responseCode = "200", description = "List of modifications of the container, empty if it does not exist")
    public ResponseEntity<List<ModificationInfos>> getNetworkModifications(@Parameter(description = "Container UUID") @PathVariable("containerUuid") UUID containerUuid,
                                                                           @Parameter(description = "Only metadata") @RequestParam(name = "onlyMetadata", required = false,
                                                                                   defaultValue = "false") Boolean onlyMetadata,
                                                                           @Parameter(description = "Stashed modifications") @RequestParam(name = "onlyStashed", required = false,
                                                                                   defaultValue = "false") Boolean onlyStashed,
                                                                           @RequestHeader(name = HEADER_USER_ID, required = false) String userId) {
        List<ModificationInfos> modifications = networkModificationService.getNetworkModifications(containerUuid, onlyMetadata,
            onlyStashed ? StashedFilter.STASHED : StashedFilter.ALL);
        if (userId != null) {
            modificationPermissionService.addPermissions(modifications, userId);
        }
        return ResponseEntity.ok().body(modifications);
    }

    @GetMapping(value = "/containers/{containerUuid}/network-modifications/export", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the modifications of a container (group or composite) to export")
    @ApiResponse(responseCode = "200", description = "List of modifications of the container to export")
    public ResponseEntity<NetworkModificationExportInfos> getNetworkModificationsToExport(@Parameter(description = "Container UUID") @PathVariable("containerUuid") UUID containerUuid) {
        return ResponseEntity.ok().body(networkModificationService.getNetworkModificationsInfosToExport(containerUuid));
    }

    @GetMapping(value = "/containers/{containerUuid}/network-modifications/verify", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Check if all the modifications from a list belong to a container (group or composite), including through modification references")
    @ApiResponse(responseCode = "200", description = "List of modifications")
    public ResponseEntity<List<ModificationInfos>> verifyNetworkModifications(@Parameter(description = "Container UUID") @PathVariable("containerUuid") UUID containerUuid,
                                                                              @Parameter(description = "Modifications UUID") @RequestParam(name = "uuids") Set<UUID> modificationUuids) {
        networkModificationService.verifyModifications(containerUuid, modificationUuids);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/containers/{containerUuid}/network-modifications-count", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the modification count of a container (group or composite)")
    @ApiResponse(responseCode = "200", description = "Count of the container's modifications")
    public ResponseEntity<Integer> getNetworkModificationsCount(@Parameter(description = "Container UUID") @PathVariable("containerUuid") UUID containerUuid,
                                                                @Parameter(description = "Stashed modifications") @RequestParam(name = "stashed", required = false,
                                                                        defaultValue = "false") Boolean stashed) {
        return ResponseEntity.ok().body(networkModificationService.getNetworkModificationsCount(containerUuid, stashed));
    }

    @PostMapping(value = "/groups/{sourceGroupUuid}/duplicate")
    @Operation(summary = "Create a modification group based on another group")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The group and its modifications have been duplicated")})
    public ResponseEntity<Void> duplicateGroup(@RequestParam("groupUuid") UUID groupUuid,
                                               @PathVariable("sourceGroupUuid") UUID sourceGroupUuid,
                                               @Parameter(description = "Root network tags of the study the group belongs to, which the copies are associated with")
                                               @RequestParam("rootNetworkTags") List<String> rootNetworkTags) {
        networkModificationService.duplicateGroup(sourceGroupUuid, groupUuid, rootNetworkTags);
        return ResponseEntity.ok().build();
    }

    @PostMapping(value = "/groups/duplication", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Duplicate modification groups into new groups, all or nothing",
        description = "Each source group is copied into its own new target group, in a single transaction: only the unstashed modifications are copied, "
            + "and a target group is created even when its source group is empty. Nothing is duplicated when one of the groups is invalid.")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "The groups and their modifications have been duplicated"),
        @ApiResponse(responseCode = "400", description = "A target group is missing or is given for several source groups"),
        @ApiResponse(responseCode = "404", description = "At least one source group does not exist"),
        @ApiResponse(responseCode = "409", description = "At least one target group already exists")
    })
    public ResponseEntity<Void> duplicateGroups(@Parameter(description = "Target group UUID by source group UUID")
                                                @RequestBody Map<UUID, UUID> targetGroupUuidBySourceGroupUuid,
                                                @Parameter(description = "Root network tags the copies are associated with, none by default")
                                                @RequestParam(value = "rootNetworkTags", required = false, defaultValue = "") List<String> rootNetworkTags) {
        networkModificationService.duplicateGroups(targetGroupUuidBySourceGroupUuid, rootNetworkTags);
        return ResponseEntity.ok().build();
    }

    /**
     * Fetches all the modification-references of the group, nested ones included, and asks the owner of the group (study-server)
     * to recreate their references in directory-server. To be called once the group is resolvable by its owner (i.e. after a node duplication).
     */
    @PostMapping(value = "/groups/sharing-links", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Notify the creation of sharing links for all the modification references of groups, including in their composites")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The creation of the sharing links of the groups has been notified")})
    public ResponseEntity<Void> createSharingLinks(@RequestBody List<UUID> groupUuids,
                                                   @RequestParam(value = "recreate", required = false, defaultValue = "false") boolean recreate,
                                                   @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.createSharingLinks(groupUuids, recreate, userId);
        return ResponseEntity.ok().build();
    }

    @PutMapping(value = "/groups/{groupUuid}/network-modifications/move", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Move modifications from a single origin group (or its composites) into a single target group (or its composites), in request order")
    @ApiResponse(responseCode = "200", description = "The modifications have been moved.")
    public CompletableFuture<ResponseEntity<NetworkModificationsResult>> moveModifications(
            @Parameter(description = "target group UUID") @PathVariable("groupUuid") UUID targetGroupUuid,
            @Parameter(description = "origin group UUID (defaults to the target group)") @RequestParam(value = "originGroupUuid", required = false) UUID originGroupUuid,
            @Parameter(description = "apply modifications entering the target group (default true)")
            @RequestParam(value = "build", required = false, defaultValue = "true") Boolean canApply,
            @RequestBody Pair<List<ModificationMoveInfos>, List<ModificationApplicationContext>> moveContextInfos,
            @RequestHeader(HEADER_USER_ID) String userId) {
        return networkModificationService.moveModifications(Objects.requireNonNullElse(originGroupUuid, targetGroupUuid), targetGroupUuid,
                        moveContextInfos.getFirst(), moveContextInfos.getSecond(), canApply, userId)
                .thenApply(ResponseEntity.ok()::body);
    }

    @PutMapping(value = "/groups/{targetContainerUuid}/network-modifications/copy", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Copy modifications into a group, from a list or from a whole group")
    @ApiResponse(responseCode = "200", description = "The modifications have been copied.")
    public CompletableFuture<ResponseEntity<NetworkModificationsResult>> copyModifications(
            @PathVariable("targetContainerUuid") UUID targetGroupUuid,
            @RequestParam(value = "sourceContainerUuid", required = false) UUID sourceContainerUuid,
            @RequestBody Pair<List<UUID>, List<ModificationApplicationContext>> modificationContextInfos) {
        return networkModificationService.duplicateModifications(targetGroupUuid, sourceContainerUuid, modificationContextInfos.getFirst(), modificationContextInfos.getSecond())
                .thenApply(ResponseEntity.ok()::body);
    }

    @PutMapping(value = "/network-modifications/unshare")
    @Operation(summary = "Unshare a list of reference modifications and copy the referenced composites in their place")
    @ApiResponse(responseCode = "200", description = "The reference modifications have been replaced with copies of their referenced composite")
    public void unshareModification(@Parameter(description = "Network modification UUIDs") @RequestBody List<UUID> referenceModificationUuids,
                                    @RequestHeader(HEADER_USER_ID) String userId) {
        referenceModificationUuids.forEach(uuid -> networkModificationService.unshareModification(uuid, userId));
    }

    @DeleteMapping(value = "/groups/{groupUuid}")
    @Operation(summary = "Delete the modifications group")
    @ApiResponse(responseCode = "200", description = "Modifications group deleted")
    public ResponseEntity<Void> deleteModificationGroup(@Parameter(description = "Group UUID") @PathVariable("groupUuid") UUID groupUuid,
                                                        @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.deleteModificationGroups(List.of(groupUuid), userId);
        return ResponseEntity.ok().build();
    }

    @DeleteMapping(value = "/groups")
    @Operation(summary = "Delete the given modification groups")
    @ApiResponse(responseCode = "200", description = "Modifications groups are deleted")
    public ResponseEntity<Void> deleteModificationGroups(@Parameter(description = "Group UUIDs") @RequestBody List<UUID> groupUuids,
                                                         @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.deleteModificationGroups(groupUuids, userId);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/standalone/{uuid}", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get an standalone network modification")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "The standalone network modification was returned"),
        @ApiResponse(responseCode = "404", description = "The standalone network modification was not found")
    })
    public ResponseEntity<AbstractModification> getStandaloneNetworkModification(
            @Parameter(description = "Network modification UUID") @PathVariable("uuid") UUID networkModificationUuid) {
        return ResponseEntity.ok().body(networkModificationService.getStandaloneNetworkModification(networkModificationUuid));
    }

    // This endpoint's implementation might have an issue with the number of modifications that can be requested at once.
    // If this issue ever occurs, it might be necessary to change this into a POST endpoint with RequestBody instead of RequestParam for the list of UUIDs.
    @GetMapping(value = "/network-modifications/standalone", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get an abstract network modification")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "The standalone network modification was returned"),
        @ApiResponse(responseCode = "404", description = "The standalone network modification was not found")
    })
    public ResponseEntity<Map<UUID, AbstractModification>> getAbstractNetworkModifications(
        @Parameter(description = "Network modification UUIDs") @RequestParam("uuids") List<UUID> networkModificationUuids,
        @Parameter(description = "Return 404 if at least one modification is not found") @RequestParam(value = "errorOnModificationNotFound",
                required = false, defaultValue = "true") boolean errorOnModificationNotFound) {
        return ResponseEntity.ok().body(networkModificationService.getStandaloneNetworkModifications(networkModificationUuids, errorOnModificationNotFound));
    }

    @PostMapping(value = "/network-modifications", params = "groupUuid", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Create a network modification")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "The network modification was created"),
        @ApiResponse(responseCode = "404", description = "The network or equipment was not found")})
    public CompletableFuture<ResponseEntity<NetworkModificationsResult>> createNetworkModification(
        @Parameter(description = "Group UUID") @RequestParam(name = "groupUuid") UUID groupUuid,
        @RequestBody Pair<ModificationInfos, List<ModificationApplicationContext>> modificationContextInfos) {
        networkModificationService.checkNetworkModification(modificationContextInfos.getFirst());
        return networkModificationService.createNetworkModification(groupUuid, modificationContextInfos.getFirst(), modificationContextInfos.getSecond()).thenApply(ResponseEntity.ok()::body);
    }

    @PutMapping(value = "/network-modifications/{uuid}", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Update a network modification")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The network modification was updated")})
    public ResponseEntity<Void> updateNetworkModification(
            @Parameter(description = "Network modification UUID") @PathVariable("uuid") UUID networkModificationUuid,
            @RequestBody ModificationInfos modificationInfos,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.updateNetworkModification(networkModificationUuid, modificationInfos, userId);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/{uuid}", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get a network modification")
    @ApiResponse(responseCode = "200", description = "The network modifications were returned")
    public ResponseEntity<ModificationInfos> getNetworkModification(
            @Parameter(description = "Network modification UUID") @PathVariable("uuid") UUID networkModificationUuid,
            @RequestHeader(name = HEADER_USER_ID, required = false) String userId) {
        ModificationInfos modification = networkModificationService.getNetworkModification(networkModificationUuid);
        if (userId != null) {
            modificationPermissionService.addPermissions(modification, userId);
        }
        return ResponseEntity.ok().body(modification);
    }

    @DeleteMapping(value = "/network-modifications", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Delete network modifications")
    @ApiResponse(responseCode = "200", description = "The network modifications were deleted")
    public ResponseEntity<Void> deleteNetworkModifications(
            @Parameter(description = "Network modification UUIDs") @RequestParam(name = "uuids") List<UUID> networkModificationUuids,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.deleteNetworkModifications(networkModificationUuids, userId);
        return ResponseEntity.ok().build();
    }

    @PostMapping(value = "/networks/{networkUuid}/build")
    @Operation(summary = "Build a network variant")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The build has been done")})
    public ResponseEntity<Void> buildVariant(@Parameter(description = "Network UUID") @PathVariable("networkUuid") UUID networkUuid,
                                             @Parameter(description = "Receiver") @RequestParam(name = "receiver", required = false) String receiver,
                                             @Parameter(description = "Workflow type") @RequestParam(name = "workflowType", required = false) WorkflowType workflowType,
                                             @Parameter(description = "Workflow infos") @RequestParam(name = "workflowInfos", required = false) String workflowInfos,
                                             @RequestBody BuildInfos buildInfos) {
        networkModificationService.buildVariantRequest(networkUuid, buildInfos, receiver, workflowType, workflowInfos);
        return ResponseEntity.ok().build();
    }

    @PutMapping(value = "/build/stop")
    @Operation(summary = "Stop a build")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The build has been stopped")})
    public ResponseEntity<Void> stopBuild(@Parameter(description = "Build receiver") @RequestParam(name = "receiver", required = false) String receiver) {
        networkModificationService.stopBuildRequest(receiver);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/catalog/line_types", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get a line types catalog")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The line types catalog is returned")})
    public ResponseEntity<List<LineTypeInfos>> getLineTypes() {
        return ResponseEntity.ok().body(lineTypesCatalogService.getAllLineTypes());
    }

    @GetMapping(value = "/network-modifications/catalog/line_types/{uuid}", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get a line type from the catalog with area and temperature but no limits")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The line types catalog is returned")})
    public ResponseEntity<LineTypeInfos> getOneLineTypeWithAreaAndTemperature(@PathVariable("uuid") UUID uuid) {
        return ResponseEntity.ok().body(lineTypesCatalogService.getLineTypesWithAreaTemperatureShapeFactors(uuid));
    }

    @GetMapping(value = "/network-modifications/catalog/line_types/{uuid}/with-limits", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get a line type from the catalog with the limits associated with requested area, temperature and shape factor")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The line types catalog is returned")})
    public ResponseEntity<LineTypeInfos> getOneLineTypeWithLimits(@PathVariable UUID uuid, @RequestParam String area,
                                                                  @RequestParam(required = false) String temperature,
                                                                  @RequestParam(required = false) String shapeFactor) {
        LineTypeInfos test = lineTypesCatalogService.getLineTypesWithLimits(uuid, area, temperature, shapeFactor);
        return ResponseEntity.ok().body(test);
    }

    @PutMapping(value = "/network-modifications", produces = MediaType.APPLICATION_JSON_VALUE, params = "stashed")
    @Operation(summary = "stash or unstash network modifications")
    @ApiResponse(responseCode = "200", description = "The network modifications were stashed")
    public ResponseEntity<Void> stashNetworkModifications(
            @RequestHeader(HEADER_USER_ID) String userId,
            @Parameter(description = "Network modification UUIDs") @RequestParam("uuids") List<UUID> networkModificationUuids,
            @Parameter(description = "Group UUID") @RequestParam("groupUuid") UUID groupUuid,
            @Parameter(description = "stash or unstash network modifications") @RequestParam(name = "stashed", defaultValue = "true") Boolean stashed) {
        if (Boolean.TRUE.equals(stashed)) {
            networkModificationService.stashNetworkModifications(groupUuid, networkModificationUuids, userId);
            networkModificationService.reorderNetworkModifications(groupUuid, Boolean.FALSE);
        } else {
            networkModificationService.restoreNetworkModifications(groupUuid, networkModificationUuids);
            networkModificationService.reorderNetworkModifications(groupUuid, Boolean.TRUE);
        }
        return ResponseEntity.ok().build();
    }

    /**
     * @return one entry per modification-reference found among networkModificationUuids
     */
    @GetMapping(value = "/references", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "fetch references of the network modifications")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The references data were returned")})
    public ResponseEntity<List<ModificationReferenceData>> getModificationsReferences(
            @Parameter(description = "Network modification UUIDs") @RequestParam("uuids") List<UUID> networkModificationUuids) {
        List<ModificationReferenceData> referencesData = networkModificationService.getModificationsReferences(networkModificationUuids, false);
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(referencesData);
    }

    /**
     * filters out the netmods which are not references and returns the references data as :
     * referenced element uuid -> container of the reference (uuid of the composite if there is one, null if it is at the root level)
     */
    @GetMapping(value = "/containers/{containerUuid}/references", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Fetches references data of all the network modifications in a container (group or composite), including in the composites' submodifications")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The references data were returned")})
    public ResponseEntity<List<ModificationReferenceData>> getAllReferencesDataFromContainer(
            @Parameter(description = "Container UUID") @PathVariable("containerUuid") UUID containerUuid) {
        return ResponseEntity.ok(networkModificationService.getModificationReferences(containerUuid));
    }

    @GetMapping(value = "/containers/references/exists", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Whether any of the containers (groups or composites) holds a modification reference, including nested in their composites")
    @ApiResponse(responseCode = "200", description = "true if at least one modification reference is found")
    public ResponseEntity<Boolean> hasModificationReferences(
            @Parameter(description = "Container UUIDs") @RequestParam("uuids") List<UUID> containerUuids) {
        return ResponseEntity.ok().body(networkModificationService.hasModificationReferences(containerUuids));
    }

    // POST as the uuids of a whole study tree would exceed the url length limit
    @PostMapping(value = "/containers/reference-modifications", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get those of the containers (groups or composites) holding an unstashed modification reference, including nested in their composites")
    @ApiResponse(responseCode = "200", description = "The containers holding at least one modification reference")
    public ResponseEntity<List<UUID>> getContainersWithModificationReferences(
            @Parameter(description = "Container UUIDs") @RequestBody List<UUID> containerUuids) {
        return ResponseEntity.ok().body(networkModificationService.getContainersWithModificationReferences(containerUuids));
    }

    @GetMapping(value = "/containers/references/write-access", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Whether the containers (groups or composites) point to shared modifications and, if so, whether the user can write on all, some or none of them")
    @ApiResponse(responseCode = "200", description = "The write access on the shared modifications was returned")
    public ResponseEntity<SharedModificationsWriteAccess> getReferencedModificationsWriteAccess(
            @Parameter(description = "Container UUIDs") @RequestParam("uuids") List<UUID> containerUuids,
            @RequestHeader(HEADER_USER_ID) String userId) {
        return ResponseEntity.ok().body(networkModificationService.getReferencedModificationsWriteAccess(containerUuids, userId));
    }

    @PostMapping(value = "/containers/root-network-tags/authorized", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Check that the shared modifications the user cannot write on, among the given ones and the ones" +
        " the containers or the modifications refer to, are associated with the root network tags")
    @ApiResponses(value = {
        @ApiResponse(responseCode = "200", description = "They all are associated with the tags"),
        @ApiResponse(responseCode = "403", description = "At least one of them is not associated with one of the tags")
    })
    public ResponseEntity<Void> areRootNetworkTagsAllowed(
            @Parameter(description = "Modifications to check and root network tags") @RequestBody RootNetworkTagsCheckInfos checkInfos,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.assertRootNetworkTagsAllowed(checkInfos.containerUuids(), checkInfos.modificationUuids(),
                checkInfos.sharedUuids(), checkInfos.tags(), userId);
        return ResponseEntity.ok().build();
    }

    // POST as the uuids of a whole study tree would exceed the url length limit
    @PostMapping(value = "/containers/root-network-tags/naming-restrictions", consumes = MediaType.APPLICATION_JSON_VALUE, produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the root network tags the user may associate with the content of the containers, restricted" +
        " when it refers to shared modifications the user cannot write on")
    @ApiResponse(responseCode = "200", description = "The root network tags naming restrictions were returned")
    public ResponseEntity<RestrictionsOnTags> getRootNetworkTagsNamingRestrictions(
            @Parameter(description = "Container UUIDs and tags already used, left out of the allowed tags") @RequestBody RootNetworkTagsNamingInfos rootNetworkTagsInfos,
            @RequestHeader(HEADER_USER_ID) String userId) {
        return ResponseEntity.ok().body(networkModificationService.getRootNetworkTagsNamingRestrictions(rootNetworkTagsInfos.containerUuids(),
                rootNetworkTagsInfos.usedTags(), userId));
    }

    @PutMapping(value = "/network-modifications/activation", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Updates the activation of network modifications")
    @ApiResponse(responseCode = "200", description = "The activation of the network modifications has been successfully updated")
    public ResponseEntity<Void> updateNetworkModificationActivation(
            @Parameter(description = "Network modifications UUIDs") @RequestBody List<UUID> networkModificationUuids,
            @RequestParam("active") boolean active,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.updateNetworkModificationActivation(networkModificationUuids, active, userId);
        return ResponseEntity.ok().build();
    }

    @PutMapping(value = "/network-modifications/{uuid}/name-and-description", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Update a modification name and description")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "The composite modification has been updated")})
    public ResponseEntity<Void> updateModificationNameAndDescription(
            @PathVariable("uuid") UUID modificationUuid,
            @Parameter(description = "New composite metadata") @RequestBody ModificationMetadata modificationMetadata,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.updateModificationNameAndDescription(modificationUuid, modificationMetadata, userId);
        return ResponseEntity.ok().build();
    }

    @DeleteMapping(value = "/groups/stashed-modifications")
    @Operation(summary = "Delete all the stashed modifications from given groups")
    @ApiResponse(responseCode = "200", description = "All stashed modifications from the given groups are deleted")
    public ResponseEntity<Void> deleteStashedModificationFromGroups(@Parameter(description = "Group UUIDs") @RequestBody List<UUID> groupUuids,
                                                                   @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.deleteStashedModificationFromGroups(groupUuids, userId);
        return ResponseEntity.ok().build();
    }

    @DeleteMapping(value = "/groups/{groupUuid}/references")
    @Operation(summary = "Delete all the modification references of a group")
    @ApiResponse(responseCode = "200", description = "The modification references of the group are deleted")
    public ResponseEntity<Void> deleteModificationReferences(@Parameter(description = "Group UUID") @PathVariable("groupUuid") UUID groupUuid,
                                                             @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.deleteModificationReferences(groupUuid, userId);
        return ResponseEntity.ok().build();
    }

    @PutMapping(value = "/network-modifications/root-network-applicability", consumes = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Updates the applicability of network modifications for a root network tag")
    @ApiResponse(responseCode = "200", description = "The applicability of the network modifications has been successfully updated")
    public ResponseEntity<Void> updateRootNetworkApplicability(
            @Parameter(description = "Network modifications UUIDs") @RequestBody List<UUID> networkModificationUuids,
            @Parameter(description = "Root network tag") @RequestParam("rootNetworkTag") String rootNetworkTag,
            @Parameter(description = "Applicability on this root network tag") @RequestParam("applicable") boolean applicable,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.updateRootNetworkApplicability(networkModificationUuids, rootNetworkTag, applicable, userId);
        return ResponseEntity.ok().build();
    }

    @PostMapping(value = "/network-modifications/root-network-tag")
    @Operation(summary = "Adds a root network tag to the applicabilities of the modifications of the given groups, if not present")
    @ApiResponse(responseCode = "200", description = "The root network tag has been successfully added")
    public ResponseEntity<Void> addRootNetworkTag(
            @Parameter(description = "Modification groups UUIDs") @RequestParam("groupUuids") List<UUID> groupUuids,
            @Parameter(description = "Root network tag to add") @RequestParam("newTag") String newTag) {
        networkModificationService.addRootNetworkTag(groupUuids, newTag);
        return ResponseEntity.ok().build();
    }

    @PutMapping(value = "/network-modifications/root-network-tag")
    @Operation(summary = "Renames a root network tag in the applicabilities of the modifications of the given groups")
    @ApiResponse(responseCode = "200", description = "The root network tag has been successfully renamed")
    public ResponseEntity<Void> renameRootNetworkTag(
            @Parameter(description = "Modification groups UUIDs") @RequestParam("groupUuids") List<UUID> groupUuids,
            @Parameter(description = "Root network tag to rename") @RequestParam("oldTag") String oldTag,
            @Parameter(description = "Root network tag to rename it to") @RequestParam("newTag") String newTag,
            @RequestHeader(HEADER_USER_ID) String userId) {
        networkModificationService.renameRootNetworkTag(groupUuids, oldTag, newTag, userId);
        return ResponseEntity.ok().build();
    }

    @DeleteMapping(value = "/network-modifications/root-network-tag")
    @Operation(summary = "Deletes root network tags from the applicabilities of the modifications of the given groups, and of the given modifications with their content")
    @ApiResponse(responseCode = "200", description = "The root network tags have been successfully deleted")
    public ResponseEntity<Void> deleteRootNetworkTags(
            @Parameter(description = "Modification groups UUIDs") @RequestParam(name = "groupUuids", required = false) Optional<List<UUID>> groupUuids,
            @Parameter(description = "Network modifications UUIDs, including the composites content") @RequestParam(name = "uuids", required = false) Optional<List<UUID>> modificationUuids,
            @Parameter(description = "Root network tags") @RequestParam("rootNetworkTags") List<String> rootNetworkTags) {
        networkModificationService.deleteRootNetworkTags(groupUuids.orElse(List.of()), modificationUuids.orElse(List.of()), rootNetworkTags);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/metadata", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get modifications metadata")
    @ApiResponse(responseCode = "200", description = "List of metadata used to describe modification elements")
    public ResponseEntity<List<ModificationMetadata>> getModificationsBaseInfos(@RequestParam("ids") List<UUID> ids) {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(networkModificationService.getModificationsBaseInfos(ids));
    }

    @DeleteMapping(value = "/network-modifications/index")
    @Operation(summary = "Delete indexed modifications")
    public ResponseEntity<Void> deleteIndexedModifications(@RequestParam("groupUuids") List<UUID> groupUuids,
                                                           @RequestParam("networkUuid") UUID networkUuid) {
        networkModificationService.deleteIndexedModificationGroups(groupUuids, networkUuid);
        return ResponseEntity.ok().build();
    }

    @GetMapping(value = "/network-modifications/indexation-infos", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Search modifications in elasticsearch by equipmentId")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "List of modifications found")
    })
    public ResponseEntity<Map<UUID, List<ModificationsSearchResult>>> searchModifications(
            @RequestParam("networkUuid") UUID networkUuid,
            @RequestParam(value = "userInput") String userInput) {
        return ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON)
                .body(networkModificationService.searchNetworkModifications(networkUuid, userInput));
    }

    @GetMapping(value = "/network-composite-modifications/network-modifications-with-missing-info", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Get the list of all the network modifications inside a list of composite modifications with information about missing composite modifications")
    @ApiResponse(responseCode = "200", description = "List of modifications inside the composite modifications and list of missing composite modifications UUIDs")
    public ResponseEntity<NetworkModificationsWithMissingInfo> getNetworkModificationsFromCompositeWithMissingInfo(
            @Parameter(description = "Composite modifications uuids list") @RequestParam("uuids") List<UUID> compositeModificationUuids) {
        return ResponseEntity.ok()
            .contentType(MediaType.APPLICATION_JSON)
            .body(networkModificationService.getNetworkModificationsFromCompositeWithMissingInfo(compositeModificationUuids)
            );
    }

    @GetMapping(value = "/network-modifications/busbar-sections-for-new-coupler", produces = MediaType.APPLICATION_JSON_VALUE)
    @Operation(summary = "Generate bus bar section suggestions for new coupler")
    @ApiResponses(value = {@ApiResponse(responseCode = "200", description = "List of generated bus bar sections ids")
    })
    public ResponseEntity<List<String>> getBusBarSectionsForNewCoupler(
            @Parameter(description = "Voltage level id") @RequestParam("voltageLevelId") String voltageLevelId,
            @Parameter(description = "Bus bar count") @RequestParam("busBarCount") Integer busBarCount,
            @Parameter(description = "Section count") @RequestParam("sectionCount") Integer sectionCount,
            @Parameter(description = "Switch kinds list") @RequestParam(name = "switchKindList", required = false) Optional<List<SwitchKind>> switchKindList) {
        return ResponseEntity.ok().body(networkModificationService.getBusBarSectionsForNewCoupler(voltageLevelId, busBarCount, sectionCount, switchKindList.orElse(List.of())));
    }
}
