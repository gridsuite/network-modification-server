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
| `LargeDatasetSearchTest` (Java) | vérifie les résultats de la recherche sur l'échantillon |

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

Tous les chiffres ci-dessous sont affichés par les scripts de ce dossier. Ils ont été mesurés le 3 décembre 2026 :

- avec le jar de cette branche, lancé en local ;
- avec un PostgreSQL 14 et un RabbitMQ dédiés dans docker, partant d'une base vide ;
- avec un bouchon local du filter-server qui sert les 3 filtres ;
- sur une machine de 20 cœurs.

D'une session à l'autre, les temps varient de 10 à 30 %.

### Créer une copie de l'échantillon

`monitor_resources.py ... -- load_modifications.py` : la copie est créée en 14,1 s.

```
┌────────────┬─────────────────┬─────────────────────┐
│            │ CPU moyen / max │ RAM au départ → max │
├────────────┼─────────────────┼─────────────────────┤
│ Serveur    │ 6,3 / 13 cœurs  │ 814 → 1 077 Mo      │
├────────────┼─────────────────┼─────────────────────┤
│ PostgreSQL │ 1,5 / 2,5 cœurs │ 34 → 238 Mo         │
└────────────┴─────────────────┴─────────────────────┘
```

Les 9 copies suivantes sont créées en 10,7 à 12,6 s chacune.

Avec et sans l'index, en alternant les créations sur des bases vides (`load_modifications.py`, avec le jar du commit
sans index et celui d'une version précédente de l'index, qui l'écrivait en JDBC) :

```
┌─────────────┬──────────────────┬──────────────────┐
│             │ Sans index       │ Avec index       │
├─────────────┼──────────────────┼──────────────────┤
│ 1re session │ 17,9 s et 18,6 s │ 20,3 s et 21,7 s │
├─────────────┼──────────────────┼──────────────────┤
│ 2e session  │ 25,4 s et 25,4 s │ 25,9 s et 25,0 s │
└─────────────┴──────────────────┴──────────────────┘
```

L'index coûte de 0 à 15 %, du même ordre que le bruit de la mesure.

### Chercher dans une copie, ~20 000 modifications élémentaires

`measure_search.py --repeat 20`, la base ne contenant que cette copie. Moyenne des 20 recherches :

```
┌────────────────────────────────┬───────────┬────────┐
│ Recherche                      │ Résultats │ Temps  │
├────────────────────────────────┼───────────┼────────┤
│ Charge LOAD_M_00042            │ 5         │ ~71 ms │
├────────────────────────────────┼───────────┼────────┤
│ targetP du filtre par nommage  │ 6         │ ~71 ms │
├────────────────────────────────┼───────────┼────────┤
│ 13 ouvrages                    │ 18        │ ~70 ms │
├────────────────────────────────┼───────────┼────────┤
│ 10 000 lignes électriques      │ 4 008     │ ~78 ms │
├────────────────────────────────┼───────────┼────────┤
│ targetP de tous les groupes    │ 426       │ ~70 ms │
├────────────────────────────────┼───────────┼────────┤
│ x de 10 000 lignes électriques │ 4 008     │ ~82 ms │
└────────────────────────────────┴───────────┴────────┘
```

Les résultats comptent les 4 hypothèses `NOT_EVALUABLE` de l'échantillon, remontées par toute recherche. La
recherche relit les cibles de toutes les hypothèses demandées : son temps varie peu d'une recherche à l'autre.

Pendant ces recherches (`monitor_resources.py`) :

```
┌────────────┬────────────────────────┬─────────────────────┐
│            │ CPU moyen / max        │ RAM au départ → max │
├────────────┼────────────────────────┼─────────────────────┤
│ Serveur    │ 91 % / 120 % d'un cœur │ 1 396 → 1 531 Mo    │
├────────────┼────────────────────────┼─────────────────────┤
│ PostgreSQL │ 31 % / 40 % d'un cœur  │ 242 → 243 Mo        │
└────────────┴────────────────────────┴─────────────────────┘
```

### Chercher avec 10 copies en base

```
┌──────────────────────────────────────────────────────┬─────────────────────────────┐
│                                                      │ Temps moyen d'une recherche │
├──────────────────────────────────────────────────────┼─────────────────────────────┤
│ Dans la 1re copie (`--count 9533`, 9 533 hypothèses) │ ~99 à 113 ms                │
├──────────────────────────────────────────────────────┼─────────────────────────────┤
│ Dans les 10 copies (95 330 hypothèses)               │ ~1,0 s                      │
└──────────────────────────────────────────────────────┴─────────────────────────────┘
```

Le temps suit surtout le nombre d'hypothèses demandées : 10 fois plus d'hypothèses demandées le multiplient par ~13,
10 fois plus d'hypothèses en base le rallongent de ~40 %.

### Et sans l'index ?

Sans l'index, la recherche chargeait tout le contenu des hypothèses : **autour de 4 s** dans une copie, quels que
soient les critères. Ce chiffre a été mesuré avec `measure_search.py --content` du commit sans index.
