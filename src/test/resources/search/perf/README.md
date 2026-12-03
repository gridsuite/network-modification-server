# Tests de performance de la recherche de modifications

> **Matériel de test de performance, pas du code de production.** Tout ce dossier, et le package Java
> `org.gridsuite.modification.server.search.perf` des tests, ne sert qu'à mesurer la recherche sur un gros
> échantillon. Rien n'est chargé par le serveur. Le fonctionnement de la recherche est décrit dans
> `docs/modification-search-design.md`.

| Fichier | Rôle |
|---|---|
| `large-dataset.json.gz` | l'échantillon : 9 533 hypothèses, ~20 000 modifications élémentaires |
| `create_filters.py` | crée dans le filter-server les 3 filtres qu'utilise l'échantillon |
| `load_modifications.py` | crée l'échantillon sur un network-modification-server, autant de fois que voulu |
| `measure_search.py` | chronomètre 6 recherches, dont les 2 cas de l'US |
| `monitor_resources.py` | relève le CPU et la RAM du serveur et de PostgreSQL pendant une commande |
| `LargeDataset` (Java) | génère l'échantillon. `LargeDatasetGenerator` le réécrit, à lancer à la main |
| `LargeDatasetSearchTest` (Java) | vérifie les résultats de la recherche sur l'échantillon, en CI (~25 s) |

Les scripts sont en Python 3, sans dépendance. Ils visent les serveurs démarrés par docker compose, avec l'image de
cette branche pour le network-modification-server. Chaque script a une option `--url` si les ports ne sont pas ceux
par défaut.

## L'échantillon

```
┌───────────────────────────────────────────────────────────────────────────┬─────────┐
│ Hypothèses (modifications racines)                                        │ 9 533   │
├───────────────────────────────────────────────────────────────────────────┼─────────┤
│ Modifications élémentaires (avec le contenu des tabulaires et composites) │ 19 506  │
├───────────────────────────────────────────────────────────────────────────┼─────────┤
│ Ouvrages ciblés                                                           │ 19 500  │
├───────────────────────────────────────────────────────────────────────────┼─────────┤
│ Attributs modifiés                                                        │ 245 845 │
└───────────────────────────────────────────────────────────────────────────┴─────────┘
```

On y trouve surtout de grosses modifications de lignes et de transformateurs, avec limites, régleurs et propriétés.
S'y ajoutent :

- 7 tabulaires de 1 000 à 1 500 lignes ou transformateurs ;
- des créations et des suppressions ;
- 20 composites ;
- des modifications de groupes et de charges ;
- des changements d'état ;
- des affectations par filtre ;
- des scalings, un dispatch et un script Groovy, remontés par toute recherche (`NOT_EVALUABLE`).

Le même fichier peut être créé plusieurs fois (`--runs`) : chaque copie a ses propres hypothèses, dans un nouveau
groupe, avec les mêmes ouvrages.

## 1. Créer les filtres

```bash
./create_filters.py
```

Le script crée dans le filter-server (`http://localhost:5027`) les 3 filtres qu'utilisent les modifications du
fichier, avec leurs uuids :

- un filtre par nommage des groupes `GEN_F_0` à `GEN_F_9` ;
- un filtre par critères sur les groupes ;
- un filtre par critères sur les charges.

Il suffit de le lancer une fois : les filtres déjà présents ne sont pas recréés. Sans eux, la recherche par filtre par
nommage répond 400.

## 2. Créer l'échantillon

```bash
./load_modifications.py            # une copie : ~20 000 modifications élémentaires
./load_modifications.py --runs 10  # 10 copies
```

Le script crée les hypothèses du fichier dans le network-modification-server (`http://localhost:5007`), par
8 requêtes en parallèle, comme le ferait une étude. Il ajoute leurs uuids au fichier `uuids.txt` du répertoire
courant. Le relancer en ajoute d'autres. Chaque création remplit aussi l'index de recherche.

## 3. Chercher

```bash
./measure_search.py
```

Le script cherche parmi toutes les hypothèses de `uuids.txt`, ou parmi les `--count` premières. Il fait 6 recherches,
les 2 cas de l'US d'abord :

| Recherche | Critères |
|---|---|
| `load LOAD_M_00042` | toute modification de la charge `LOAD_M_00042` |
| `targetP of the naming filter` | l'attribut `targetP` des groupes du filtre par nommage créé à l'étape 1 |
| `13 equipments` | toute modification de 13 lignes, transformateurs et groupes |
| `10000 lines` | toute modification de 10 000 lignes électriques |
| `targetP of every generator` | l'attribut `targetP` de tous les groupes |
| `x of 10000 lines` | l'attribut `x` de 10 000 lignes électriques |

Pour chaque recherche, le script affiche le nombre de résultats et le temps de `--repeat` recherches identiques
(3 par défaut). Une première recherche n'est pas comptée : juste après le démarrage du serveur, elle est plus lente.

Les logs du serveur séparent la lecture de l'index et la décision de la lib :

```
Searched <c> criteria in <n> modifications: <r> results, index <ms> ms, search <ms> ms
```

## 4. Mesurer le CPU et la RAM

```bash
./monitor_resources.py --process gridsuite-network-modification-server --container gridstudyrte-postgres-1 -- ./measure_search.py --repeat 20
./monitor_resources.py --process gridsuite-network-modification-server --container gridstudyrte-postgres-1 -- ./load_modifications.py
```

Le script lance la commande donnée après `--`. Pendant qu'elle tourne, il relève le CPU et la RAM :

- d'un conteneur docker, avec `--container` et le nom donné par `docker ps` ;
- de processus locaux, avec `--process` et une partie de leur ligne de commande, par exemple le nom du jar lancé hors
  docker.

Les 2 options peuvent être répétées. À la fin, le script affiche par cible :

- `idle` : la moyenne des 5 secondes avant la commande (`--idle`) ;
- `avg`, `max` : la moyenne et le maximum pendant la commande.

Pour le CPU, 100 % correspond à un cœur. Pour la RAM, c'est la mémoire du conteneur (`docker stats`) ou la mémoire
résidente des processus. `--csv samples.csv` écrit tous les échantillons.

Pour lire les chiffres :

- l'échantillonnage se fait environ chaque seconde. Une recherche dure quelques dizaines de millisecondes, d'où
  `--repeat 20` pour mesurer sur plusieurs secondes ;
- la RAM d'une JVM ne redescend pas : c'est sa hausse pendant la commande qui compte.

## Résultats

Mesures du 3 décembre 2026 :

- le jar de cette branche lancé en local ;
- un PostgreSQL 14 dédié dans docker, partant d'une base vide ;
- une machine de 20 cœurs.

D'une session à l'autre, les temps varient de 10 à 30 %.

### Créer l'échantillon, une copie

Une copie se crée en 11 à 25 s selon la charge de la machine. Avec et sans l'index, en alternant les créations dans
une même session :

```
┌─────────────────┬────────────────────┬──────────────────┐
│ Créer une copie │ Sans index (avant) │ Avec index       │
├─────────────────┼────────────────────┼──────────────────┤
│ 1re session     │ 17,9 s et 18,6 s   │ 20,3 s et 21,7 s │
├─────────────────┼────────────────────┼──────────────────┤
│ 2e session      │ 25,4 s et 25,4 s   │ 25,9 s et 25,0 s │
└─────────────────┴────────────────────┴──────────────────┘
```

L'index ajoute une insertion par lot de 19 506 lignes. Il coûte de 0 à 15 %, du même ordre que le bruit de la
mesure.

Pendant la création d'une copie avec l'index (14,5 s) :

```
┌────────────┬─────────────────┬─────────────────────┐
│            │ CPU moyen / max │ RAM au départ → max │
├────────────┼─────────────────┼─────────────────────┤
│ Serveur    │ 6 / 13 cœurs    │ 0,8 → 1,06 Go       │
├────────────┼─────────────────┼─────────────────────┤
│ PostgreSQL │ 1,5 / 2,8 cœurs │ ~35 → ~220 Mo       │
└────────────┴─────────────────┴─────────────────────┘
```

La RAM du serveur monte autant avec ou sans l'index : c'est la JVM qui grandit sous la charge des requêtes.

### Chercher dans une copie, ~20 000 modifications élémentaires

Moyenne de 20 recherches identiques, la base ne contenant que cette copie :

```
┌────────────────────────────────┬───────────┬────────────────────┬────────────────────┬────────────────────┐
│ Recherche                      │ Résultats │ Temps vu du client │ Lecture de l'index │ Décision de la lib │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ Charge LOAD_M_00042            │ 5         │ ~70 ms             │ ~70 ms             │ ~5 ms              │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ targetP du filtre par nommage  │ 6         │ ~80 ms             │ ~70 ms             │ ~5 ms              │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ 13 ouvrages                    │ 18        │ ~70 ms             │ ~70 ms             │ ~5 ms              │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ 10 000 lignes électriques      │ 4 008     │ ~80 ms             │ ~70 ms             │ ~8 ms              │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ targetP de tous les groupes    │ 426       │ ~70 ms             │ ~70 ms             │ ~4 ms              │
├────────────────────────────────┼───────────┼────────────────────┼────────────────────┼────────────────────┤
│ x de 10 000 lignes électriques │ 4 008     │ ~80 ms             │ ~70 ms             │ ~8 ms              │
└────────────────────────────────┴───────────┴────────────────────┴────────────────────┴────────────────────┘
```

Le nombre de résultats compte les 4 hypothèses `NOT_EVALUABLE` de l'échantillon, remontées par toute recherche.

La recherche relit les cibles de toutes les hypothèses demandées : 19 506 lignes de l'index, quelle que soit la
recherche. Le temps est donc le même pour toutes les recherches.

Pendant 10 s de recherches enchaînées (126 recherches) :

```
┌────────────┬───────────────────────┬─────────────────┐
│            │ CPU moyen / max       │ RAM             │
├────────────┼───────────────────────┼─────────────────┤
│ Serveur    │ 74 % / 93 % d'un cœur │ 1,29 → 1,42 Go  │
├────────────┼───────────────────────┼─────────────────┤
│ PostgreSQL │ 44 % / 55 % d'un cœur │ stable, ~240 Mo │
└────────────┴───────────────────────┴─────────────────┘
```

L'index de cette copie occupe 19 506 lignes et 7 Mo, pour une base de 57 Mo.

### La taille de la base ne compte pas

Avec 10 copies en base (195 060 lignes d'index, 70 Mo, pour une base de 425 Mo) :

```
┌────────────────────────────────────────┬────────────────────────────────────────────────────────┐
│                                        │ Temps d'une recherche                                  │
├────────────────────────────────────────┼────────────────────────────────────────────────────────┤
│ Dans une copie (9 533 hypothèses)      │ ~85 ms                                                 │
├────────────────────────────────────────┼────────────────────────────────────────────────────────┤
│ Dans les 10 copies (95 330 hypothèses) │ ~0,75 à 0,9 s, dont ~0,7 à 0,8 s de lecture de l'index │
└────────────────────────────────────────┴────────────────────────────────────────────────────────┘
```

Le temps suit le nombre d'hypothèses demandées, pas la taille de la base. Pour chercher dans 100 000 hypothèses en
moins d'une seconde, il faudra pré-filtrer en SQL parmi les hypothèses demandées : voir
`docs/modification-search-design.md`.

### Et sans l'index ?

Sans l'index, la recherche chargeait tout le contenu des hypothèses depuis la base. Elle prenait **autour de 4 s**
dans une copie, quels que soient les critères, et ~35 s dans 10 copies. La RAM du serveur montait d'environ 100 Mo et
celle de PostgreSQL d'environ 500 Mo. Ces chiffres viennent du commit précédent.
