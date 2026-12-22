package org.gridsuite.modification.server.service;

import lombok.Getter;
import org.gridsuite.modification.server.dto.elasticsearch.ModificationApplicationInfos;
import org.gridsuite.modification.server.elasticsearch.ESConfig;
import org.gridsuite.modification.server.elasticsearch.ModificationApplicationInfosRepository;
import org.gridsuite.modification.server.entities.ModificationApplicationEntity;
import org.gridsuite.modification.server.repositories.ModificationApplicationRepository;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.data.elasticsearch.core.ElasticsearchOperations;
import org.springframework.data.elasticsearch.core.IndexOperations;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.server.ResponseStatusException;

import java.util.List;
import java.util.UUID;

@Service
public class SupervisionService {
    private final ModificationApplicationInfosRepository modificationApplicationInfosRepository;
    private final ModificationApplicationRepository modificationApplicationRepository;
    private final ElasticsearchOperations elasticsearchOperations;
    private final NetworkModificationService networkModificationService;

    private static final int SHARING_LINKS_GROUPS_BATCH_SIZE = 100;

    @Value(ESConfig.MODIFICATIONS_INDEX_NAME)
    @Getter
    private String modificationIndexName;

    public SupervisionService(ModificationApplicationInfosRepository modificationApplicationInfosRepository,
                              ModificationApplicationRepository modificationApplicationRepository,
                              ElasticsearchOperations elasticsearchOperations,
                              NetworkModificationService networkModificationService) {
        this.modificationApplicationInfosRepository = modificationApplicationInfosRepository;
        this.modificationApplicationRepository = modificationApplicationRepository;
        this.elasticsearchOperations = elasticsearchOperations;
        this.networkModificationService = networkModificationService;
    }

    /**
     * Asks the recreation of the sharing links of the groups holding modification-references
     * (RECREATE notifications, handled by study-server which registers them in directory-server)
     * @return the groups whose sharing links recreation was asked
     */
    public List<UUID> recreateModificationReferenceSharingLinks(String userId) {
        List<UUID> groupUuids = networkModificationService.getGroupIdsWithReferences();
        networkModificationService.createSharingLinks(groupUuids, true, userId);
        return groupUuids;
    }

    @Transactional(readOnly = true)
    public long getIndexModificationsCount() {
        return modificationApplicationInfosRepository.count();
    }

    @Transactional(readOnly = true)
    public long getModificationsToReindexCount() {
        return modificationApplicationRepository.count();
    }

    @Transactional
    public void reindexByNetworkUuid(UUID networkUuid) {
        modificationApplicationInfosRepository.deleteAllByNetworkUuid(networkUuid);
        modificationApplicationInfosRepository.saveAll(modificationApplicationRepository.findWithModificationByNetworkUuid(networkUuid).stream().map(
            ModificationApplicationEntity::toModificationApplicationInfos
        ).toList());
    }

    public List<UUID> getNetworkUuids() {
        return modificationApplicationRepository.findDistinctNetworkUuids();
    }

    public void recreateIndex() {
        IndexOperations indexOperations = elasticsearchOperations.indexOps(ModificationApplicationInfos.class);
        boolean isDeleted = indexOperations.delete();
        if (!isDeleted) {
            throw new ResponseStatusException(HttpStatus.INTERNAL_SERVER_ERROR,
                "Failed to delete modifications ElasticSearch index");
        }

        boolean isCreated = indexOperations.createWithMapping();
        if (!isCreated) {
            throw new ResponseStatusException(HttpStatus.INTERNAL_SERVER_ERROR,
                "Failed to create modifications ElasticSearch index");
        }
    }
}
