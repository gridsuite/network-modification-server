# Mesurer la recherche de modifications

3 scripts Python 3, sans dépendance, pour les serveurs démarrés par docker compose, avec l'image de cette branche
pour le network-modification-server. Chaque script a une option `--url` si les ports ne sont pas ceux par défaut.

## 1. Créer les filtres

```bash
./create_filters.py
```

Crée dans le filter-server (`http://localhost:5027`) les 3 filtres qu'utilisent les modifications du fichier, avec
leurs uuids : un filtre par nommage des groupes `GEN_F_0` à `GEN_F_9`, un filtre par critères sur les groupes, un
autre sur les charges. Une seule fois suffit : les filtres déjà là ne sont pas recréés.

## 2. Créer les modifications

```bash
./load_modifications.py --runs 10
```

Crée `--runs` fois les 9 533 modifications de `../modifications-search-dataset.json.gz` dans le
network-modification-server (`http://localhost:5007`), chaque fois dans un nouveau groupe (environ 15 s par fois),
et ajoute leurs uuids au fichier `uuids.txt` du répertoire courant. Relancer le script en ajoute d'autres.

Le fichier contient en majorité des modifications de lignes et de transformateurs (limites, régleurs, propriétés),
des tabulaires, des créations, des composites, des modifications par filtre et un script Groovy. Il est généré par
`ModificationSearchDataset`.

## 3. Mesurer

```bash
./measure_search.py
```

Cherche parmi toutes les modifications de `uuids.txt` (ou les `--count` premières), avec 6 recherches :

| Recherche | Critères |
|---|---|
| `load LOAD_M_00042` | toute modification de la charge `LOAD_M_00042` |
| `targetP of the naming filter` | l'attribut `targetP` des groupes du filtre par nommage créé à l'étape 1 |
| `13 equipments` | toute modification de 13 lignes, transformateurs et groupes |
| `10000 lines` | toute modification de 10 000 lignes électriques |
| `targetP of every generator` | l'attribut `targetP` de tous les groupes |
| `x of 10000 lines` | l'attribut `x` de 10 000 lignes électriques |

Pour chaque recherche, le script affiche le nombre de résultats et le temps de 3 recherches identiques (`--repeat`).
Une recherche est faite avant sans être affichée, car la première après le démarrage du serveur est plus lente
(connexions à la base, classes à charger) et fausserait la mesure.

Les logs du serveur séparent le temps de chargement des modifications et celui de la recherche :

```
Searched <c> criteria in <n> modifications: <r> results, loading <ms> ms, search <ms> ms
```

## Résultats

Mesurés en local : le jar de cette branche, avec le PostgreSQL du docker compose, sur une base contenant 10 copies
du fichier ; chaque temps est la moyenne de 2 recherches, vu du client. D'une session à l'autre, sur la même
machine, les temps varient jusqu'à ~30 %.

Ce que la recherche parcourt :

```
┌────────────────────────────────────┬─────────┬──────────┬───────────┐
│                                    │ 1 copie │ 2 copies │ 10 copies │
├────────────────────────────────────┼─────────┼──────────┼───────────┤
│ Hypothèses (modifications racines) │ 9 533   │ 19 066   │ 95 330    │
├────────────────────────────────────┼─────────┼──────────┼───────────┤
│ Modifications élémentaires         │ 19 506  │ 39 012   │ 195 060   │
├────────────────────────────────────┼─────────┼──────────┼───────────┤
│ Ouvrages ciblés                    │ 19 500  │ 39 000   │ 195 000   │
├────────────────────────────────────┼─────────┼──────────┼───────────┤
│ Attributs modifiés parcourus       │ 245 845 │ 491 690  │ 2 458 450 │
├────────────────────────────────────┼─────────┼──────────┼───────────┤
│ Taille en base                     │ ~37 Mo  │ ~74 Mo   │ ~353 Mo   │
└────────────────────────────────────┴─────────┴──────────┴───────────┘
```

Avec `default_batch_fetch_size` à 256 (la configuration de la branche), entre parenthèses le nombre de résultats :

```
┌─────────────────────────────────┬────────────────┬────────────────┬────────────────┐
│ Recherche (nombre de résultats) │ 1 copie        │ 2 copies       │ 10 copies      │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ Charge LOAD_M_00042             │ ~4,0 s (3)     │ ~7,1 s (6)     │ ~38 s (30)     │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ targetP du filtre par nommage   │ ~3,8 s (5)     │ ~7,4 s (10)    │ ~34 s (50)     │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ 13 ouvrages                     │ ~3,9 s (17)    │ ~7,3 s (34)    │ ~34 s (170)    │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ 10 000 lignes électriques       │ ~3,7 s (4 005) │ ~7,4 s (8 010) │ ~37 s (40 050) │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ targetP de tous les groupes     │ ~3,6 s (425)   │ ~7,4 s (850)   │ ~40 s (4 250)  │
├─────────────────────────────────┼────────────────┼────────────────┼────────────────┤
│ x de 10 000 lignes électriques  │ ~3,6 s (4 005) │ ~7,2 s (8 010) │ ~39 s (40 050) │
└─────────────────────────────────┴────────────────┴────────────────┴────────────────┘
```

Sans `default_batch_fetch_size` ; pour 10 copies, 5 fois le temps de 2 copies, le temps étant proportionnel au
nombre d'hypothèses :

```
┌────────────────────────────────┬─────────┬──────────┬─────────────────────┐
│ Recherche                      │ 1 copie │ 2 copies │ 10 copies           │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ Charge LOAD_M_00042            │ ~10,5 s │ ~16,6 s  │ théoriquement ~83 s │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ targetP du filtre par nommage  │ ~10,4 s │ ~16,9 s  │ théoriquement ~85 s │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ 13 ouvrages                    │ ~9,3 s  │ ~18,1 s  │ théoriquement ~90 s │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ 10 000 lignes électriques      │ ~8,8 s  │ ~18,2 s  │ théoriquement ~91 s │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ targetP de tous les groupes    │ ~8,5 s  │ ~16,8 s  │ théoriquement ~84 s │
├────────────────────────────────┼─────────┼──────────┼─────────────────────┤
│ x de 10 000 lignes électriques │ ~8,8 s  │ ~16,8 s  │ théoriquement ~84 s │
└────────────────────────────────┴─────────┴──────────┴─────────────────────┘
```

À volume égal, toutes les recherches coûtent le même temps : presque tout est le chargement des hypothèses depuis
la base. La recherche elle-même, dans les logs du serveur, prend de 50 à 100 ms pour 1 copie, et de 0,5 à 0,9 s
pour 10 copies.

## Sans `default_batch_fetch_size`

`hibernate.default_batch_fetch_size` est à 256 dans `config/application.yaml` : il divise par ~2,3 le temps de
chargement. Pour mesurer sans, ajouter au service network-modification-server du docker compose, puis le redémarrer :

```yaml
environment:
  SPRING_APPLICATION_JSON: '{"spring":{"jpa":{"properties":{"hibernate.default_batch_fetch_size":1}}}}'
```
