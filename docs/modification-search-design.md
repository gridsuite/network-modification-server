# Recherche de modifications : conception et limites

Le besoin : retrouver, parmi des hypothèses (modifications), celles qui agissent sur des ouvrages et,
si on le précise, sur certains de leurs attributs. Par exemple :

- les hypothèses qui ciblent la consommation `ABC` ;
- les hypothèses qui ciblent la consigne de puissance active (`targetP`) de tous les groupes d'un filtre par nommage.

La recherche se fait **d'après le contenu des hypothèses seulement, sans réseau**. On ne peut donc pas évaluer ce
que donnerait un filtre par critères : on dit seulement que l'hypothèse passe par un filtre sur le type cherché.

Les tests de performance, et comment les relancer : `src/test/resources/search/perf/README.md`.

## L'API

```
POST /v1/network-modifications/search
{
  "modificationUuids": [ ... ],                     les hypothèses où chercher
  "criteria": [                                     un OU entre les critères
    { "equipmentType": "LOAD", "equipmentIds": ["ABC"] },
    { "equipmentType": "GENERATOR", "namingFilterIds": ["<filtre>"], "attributes": ["targetP"] }
  ]
}
```

Un **critère** (`SearchCriterion`) combine :

- un type d'ouvrage, obligatoire ;
- des ouvrages et/ou des filtres par nommage. Sans eux, le critère vaut pour tous les ouvrages du type ;
- des attributs. Sans eux, toute modification de l'ouvrage compte.

Les éléments d'un critère se combinent en ET. Une hypothèse est trouvée si elle correspond à au moins un critère. Un
filtre absent, ou par critères, donné dans `namingFilterIds` est refusé (400).

Le **résultat** (`ModificationSearchResult`) donne, par hypothèse trouvée, dans l'ordre demandé :

| Champ | Contenu |
|---|---|
| `matchType` | `DIRECT`, `POTENTIAL` ou `NOT_EVALUABLE`, voir plus bas |
| `equipmentIds` | les ouvrages cherchés qu'elle nomme |
| `criteriaBasedFilterIds` | les filtres par critères qui la rendent `POTENTIAL` |
| `equipmentTypes` | les types cherchés qu'elle touche sans nommer d'ouvrage |
| `attributes` | les attributs cherchés qu'elle modifie |

## La conception

```
 CRÉATION d'une hypothèse                         RECHERCHE
 ────────────────────────                         ─────────
 getTargetsStream()  "sur quoi j'agis"            1. lire dans l'index les cibles    (serveur)
 (lib, par type de DTO)                              des hypothèses demandées
        │                                                     │
        ▼                                                     ▼
 table modification_search_target  ───────────►   2. décider pour chacune :          (lib)
 (serveur, même transaction)                         DIRECT, POTENTIAL,
                                                     NOT_EVALUABLE ou rien
```

Le contenu des hypothèses n'est jamais relu à la recherche, seulement l'index.

### 1. Chaque modification dit sur quoi elle agit

`ModificationInfos.getTargetsStream()` renvoie des **cibles** (`ModificationTarget`), de 3 formes :

| Cible | Exemple |
|---|---|
| `Equipment(id, type, attributs)` | modification de la ligne `L1` : `r`, `x` |
| `Filter(filtre, type, attributs)` | affectation de `targetP` aux groupes d'un filtre |
| `NotEvaluable` | script Groovy, ou type de modification pas encore traité |

Des attributs vides veulent dire **l'ouvrage entier** (création, suppression...). Cette méthode est le seul endroit qui
lit le contenu des DTO. Seules 10 classes la redéfinissent ou en ajustent le détail (type, attributs) :

| Classe | Modifications couvertes | Cibles |
|---|---|---|
| `ModificationInfos` | toutes les autres | `NotEvaluable` : remontée par toute recherche |
| `EquipmentModificationInfos` | toute modification d'un ouvrage : ligne, transfo, groupe, charge, batterie, shunt, CSPR, poste, site, HVDC... | l'ouvrage, avec les attributs lus par réflexion, plus les cibles des modifications qu'elle contient (stations d'une HVDC, site créé avec un poste, interrupteurs d'une topologie) |
| `EquipmentCreationInfos`, `EquipmentDeletionInfos` | créations, suppressions | l'ouvrage entier |
| `OperatingStatusModificationInfos` | changements d'état | l'ouvrage, de type inconnu, attribut `operatingStatus` |
| `EquipmentAttributeModificationInfos` | modification d'un attribut (`open` d'un interrupteur...) | l'ouvrage, attribut nommé |
| `TabularBaseInfos`, `CompositeModificationInfos` | tabulaires, composites | les cibles de leur contenu |
| `ModificationByAssignmentInfos`, `ByFormulaModificationInfos` | affectations, formules | un `Filter` par filtre, avec le champ édité traduit par `AttributeNames` : `ACTIVE_POWER_SET_POINT` donne `targetP` pour un groupe, `p0` pour une charge |

**Les types pas encore traités** sont `NotEvaluable`, donc remontés à chaque recherche :

- scaling, dispatch de production ;
- suppression par filtre ;
- piquage, découpage et rattachement de lignes ;
- couplage, section et topologie de poste ;
- déplacement de départs ;
- voltage init ;
- référence ;
- réduction de réseau, ajustement des bilans.

On peut les ajouter un par un, en redéfinissant `getTargetsStream`, sans toucher au reste.

**La réflexion** (`ModifiedAttributes`) parcourt tous les champs d'une modification d'ouvrage :

| Champ | Attribut ? |
|---|---|
| `AttributeModification` renseigné (`r`, `targetP`...) | oui, avec le nom du champ |
| collection non vide (limites, propriétés, steps...) | oui, en bloc : `operationalLimitsGroups` |
| objet imbriqué du DTO (régleur...) | on y descend, avec un préfixe : `ratioTapChanger.targetV` |
| modification imbriquée (station d'une HVDC...) | non : ses cibles s'ajoutent à celles de la modification |
| `equipmentId`, autre champ simple (booléen, énumération) | non, c'est une option de la modification (`applySegmentsLimits`...) |

Un champ `AttributeModification` ajouté demain à un DTO est couvert sans rien écrire. Une modification d'ouvrage
sans `equipmentId` est `NotEvaluable` : la recherche ne fait jamais échouer une création.

### 2. L'index, rempli à la création

`ModificationSearchService.index` enregistre une ligne par cible dans `modification_search_target`, dans la transaction
de `NetworkModificationRepository.saveModificationInfos`. L'entité `ModificationSearchTargetEntity` suit le modèle de
`ModificationApplicationEntity` :

| Colonne | Contenu |
|---|---|
| `id` | un UUID |
| `modification_id` | l'hypothèse racine, indexée ; clé étrangère avec suppression en cascade |
| `modification_type` | son type |
| `target_kind` | `EQUIPMENT`, `FILTER` ou `NOT_EVALUABLE` |
| `equipment_type`, `equipment_id`, `filter_id` | ce qui est ciblé |
| `attributes` | en JSON, `["r","x","ratioTapChanger.targetV"]`, vide pour l'ouvrage entier |

### 3. La recherche

`ModificationSearchService.search` :

1. lit dans l'index les cibles des hypothèses demandées, par lots de 1 000. La requête JPQL filtre sur
   `t.modification.id` et lit des `ModificationSearchTargetEntity.Row` plutôt que des entités : la requête dérivée de
   Spring Data joignait `modification` et parcourait toute la table, et charger des entités doublait le temps ;
2. passe la main à `ModificationSearch.searchTargets` (lib). La lib charge en un appel au filter-server les filtres des
   critères et des hypothèses, pour savoir lesquels sont par nommage, puis applique les règles ci-dessous.

Toute la décision est dans la lib, testée sans base ni serveur.

## Les règles de décision

| L'hypothèse... | Résultat |
|---|---|
| nomme un ouvrage cherché, directement ou dans un tabulaire, une composite, une modification imbriquée | `DIRECT` |
| passe par un filtre par nommage qui liste un ouvrage cherché | `DIRECT` |
| passe par un filtre par critères, ou introuvable, sur un type cherché | `POTENTIAL` |
| agit sur un ouvrage de type inconnu, et un critère vise tout un type | `POTENTIAL` |
| ne peut pas être évaluée | `NOT_EVALUABLE` |

Quand plusieurs cas s'appliquent, le plus sûr l'emporte : `DIRECT`, puis `POTENTIAL`, puis `NOT_EVALUABLE`. Si des
attributs sont cherchés, la cible doit en modifier un, ou viser l'ouvrage entier. Chercher `ratioTapChanger` trouve
aussi `ratioTapChanger.targetV`.

## Les limites

### `POTENTIAL` : ce qu'on ne peut pas savoir sans réseau

`POTENTIAL` veut dire que l'hypothèse **peut** toucher un ouvrage cherché, selon le réseau sur lequel elle sera
appliquée :

| Cas | Exemple | Pourquoi on ne sait pas |
|---|---|---|
| Filtre par critères | affectation de `targetP` aux groupes « id commence par GEN » | la liste des groupes dépend du réseau |
| Filtre introuvable | le filtre a été supprimé du filter-server | on ne sait plus ce qu'il contient : traité comme par critères |
| Type inconnu | changement d'état de `X`, recherche de « `operatingStatus` de toutes les lignes » | le DTO ne dit pas si `X` est une ligne ou un transfo |

`criteriaBasedFilterIds` et `equipmentTypes` disent pourquoi le résultat est `POTENTIAL`. À l'écran, on pourra
l'afficher à part, ou proposer d'évaluer le filtre sur un réseau choisi.

### Les cas qui demandent un réseau

La recherche lit seulement le contenu des hypothèses. Un filtre par critères ou le périmètre d'un poste ne se
résolvent que sur un réseau. On pourra les traiter par un **prétraitement** qui les évalue sur le réseau donné en
entrée et les transforme en liste d'ouvrages nommés. La recherche elle-même ne change pas.

- **Filtre par critères dans la recherche** (« les hypothèses qui touchent les groupes dont l'id commence par GEN ») :
  refusé aujourd'hui (400), seuls les filtres par nommage sont acceptés. Le prétraitement évaluerait le filtre pour
  obtenir la liste des ouvrages, puis chercherait avec cette liste.
- **Filtre par critères dans une hypothèse** (une affectation de `targetP` aux groupes d'un filtre par critères) : sans
  réseau, on ne sait pas si un groupe cherché est dans ce filtre. L'hypothèse remonte donc en `POTENTIAL`, avec l'id du
  filtre. Un prétraitement, à la demande, évaluerait ce filtre : l'hypothèse passerait en `DIRECT` si le filtre contient
  un ouvrage cherché, et serait écartée sinon.
- **Périmètre d'un poste** : on trouve aujourd'hui les hypothèses qui modifient le poste lui-même. Pour son périmètre,
  le prétraitement lirait dans le réseau les ouvrages raccordés au poste et ajouterait leurs ids à la recherche.

### Là où on est trop prudent : on remonte plus que nécessaire

On a choisi de remonter **trop plutôt que pas assez**. Une hypothèse oubliée est plus grave qu'une en trop. Les cas où
l'on remonte plus que ce que l'hypothèse fait vraiment :

| Situation | Ce qui remonte | Pourquoi |
|---|---|---|
| Groovy, types pas encore traités (scaling, dispatch, topologie, piquage...) | **toujours**, quels que soient les critères | `NOT_EVALUABLE` |
| Un filtre par critères sur les groupes | l'hypothèse remonte pour **n'importe quel** groupe cherché, même un seul nommé | on ne peut pas savoir s'il est dans le filtre |
| Une création ou une suppression | remonte pour **n'importe quel attribut** cherché de l'ouvrage | elle change l'ouvrage entier |
| Une modification sans aucun champ renseigné | remonte pour n'importe quel attribut | aucun attribut lu : traitée comme l'ouvrage entier |
| Une collection modifiée (limites, propriétés) | une seule limite changée suffit pour `operationalLimitsGroups` | la collection compte en bloc : on ne peut pas chercher `permanentLimit` seul |

Le premier cas est le plus visible : dans l'échantillon de test, 4 hypothèses (2 scalings, un dispatch, un script)
remontent à chaque recherche. C'est le prix d'un périmètre réduit au plus simple. Chaque type traité ensuite les fera
passer en `DIRECT` ou `POTENTIAL`.

### Couvre-t-on bien tous les attributs ?

On ne liste pas les attributs type par type. On s'appuie sur 3 mécanismes :

1. **La réflexion** couvre toutes les modifications d'ouvrage, et les modifications qu'elles contiennent. Un nouveau
   champ `AttributeModification` est couvert sans rien faire.
2. **Le défaut `NotEvaluable`** rattrape tout type non traité : il remonte, il n'est jamais perdu en silence.
3. **`ModificationTargetTest`** vérifie chaque famille.

Ce qui peut encore échapper :

| Risque | Exemple | Comment le verrouiller |
|---|---|---|
| Un ouvrage porté par un objet qui n'est pas une modification | les shunts d'une station LCC : ils comptent comme l'attribut `shuntCompensatorsOnSide` de la station, mais chercher le shunt par son id ne trouve pas l'hypothèse | redéfinir `getTargetsStream` de ces DTO |
| Un vrai attribut stocké dans un champ simple, que la réflexion prend pour une option | aucun repéré en relisant les DTO de modification | un test qui parcourt les sous-classes de `ModificationInfos` et échoue sur un champ simple non classé « option » |
| Un champ édité par filtre absent de la table d'alias d'`AttributeNames` | un nouveau `GeneratorField` garde son nom d'énumération et ne correspond à rien | un test qui vérifie que chaque valeur des énumérations `XxxField` a un alias |
| Le vocabulaire : on cherche avec les noms des champs du DTO (`targetP`, `voltageSetpoint`), pas ceux d'iidm ni de l'IHM | | à traduire côté IHM, ou une table de correspondance |

Ces 2 tests ne sont pas encore écrits.

### Les limites de l'index

- **Seules les créations par l'API de création sont indexées.** Une hypothèse non indexée n'est jamais trouvée, sans
  erreur. C'est la limite la plus importante. Ne passent pas par l'index :
  - les mises à jour (`updateModification`) : l'index garde l'ancien contenu ;
  - les duplications, entre autres à la copie de nœuds ou d'études ;
  - les composites créées par copie, par assemblage, à l'insertion ou à l'extraction ;
  - les hypothèses existantes, à reprendre.

  Pour aller plus loin, il faudra réindexer dans chacun de ces chemins : effacer puis réécrire les lignes à la mise à
  jour, copier les lignes en SQL à la duplication.
- L'index est figé à la création. Il ne voit pas qu'une modification d'une composite est stashée ensuite.
- **Le temps suit surtout le nombre d'hypothèses demandées** : ~70 à 110 ms pour ~10 000 hypothèses, selon la taille de
  la base, ~1 s pour ~100 000. Pour descendre, on pourra pré-filtrer en SQL **parmi les hypothèses demandées** (par `equipment_id`, puis
  par type et attribut). Un premier essai filtrait parmi toutes les hypothèses de la base : son coût suivait la taille
  de la base, il a été retiré.
- Pas de pagination : une recherche très large peut renvoyer des dizaines de milliers de résultats.
- Avec plusieurs critères, le résultat ne dit pas quel attribut va avec quel ouvrage.

## Ce que ça coûte

Sur 9 533 hypothèses (~20 000 modifications élémentaires) :

- une recherche prend ~70 à 85 ms, quels que soient les critères. Sans l'index, en chargeant tout le contenu, c'était
  ~4 s ;
- la création coûte de 0 à 15 % de plus, du même ordre que le bruit de la mesure.

Détails : `src/test/resources/search/perf/README.md`.

## Où est le code

| Lib `network-modification`, package `search` | Rôle |
|---|---|
| `ModificationTarget` | les 3 formes de cible |
| `ModifiedAttributes`, `AttributeNames` | les attributs et les modifications imbriquées par réflexion, les alias des champs édités par filtre |
| `SearchCriterion`, `ModificationSearchResult`, `ModificationMatchType` | l'entrée et la sortie |
| `SearchedModification` | une hypothèse vue par ses cibles, lues dans l'index |
| `ModificationSearch` | les règles de décision |
| + `getTargetsStream()` et ses détails dans 10 DTO | ce sur quoi agit chaque famille |

| Serveur | Rôle |
|---|---|
| `ModificationSearchController` | `POST /v1/network-modifications/search`, 400 pour un filtre invalide |
| `ModificationSearchService` | écriture de l'index à la création ; à la recherche, lecture de l'index puis décision de la lib |
| `ModificationSearchTargetEntity`, `ModificationSearchTargetRepository` | la table et sa lecture par hypothèses |
| `changelog_20261203T165308Z.xml` | la table, généré par `mvn clean compile liquibase:update liquibase:diff -Dpowsybl.liquibase.generate` |

Tests :

- **Lib** : `ModificationTargetTest` vérifie les cibles de chaque famille de DTO, `ModificationSearchTest` les règles,
  sans base.
- **Serveur** : `ModificationSearchSimpleTest` cherche de bout en bout dans 10 hypothèses décrites en JSON dans
  `src/test/resources/search/simple`, à suivre au débogueur.
- **Perf, pas de la prod** : `search.perf.LargeDatasetSearchTest` vérifie les résultats sur l'échantillon de
  ~20 000 modifications.
