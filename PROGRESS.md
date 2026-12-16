# Journal d'avancement - Social Professions Statistical Observatory

## Lot G - Publication définitive (16 décembre 2026)

Contrôles avant exposition : historique Git, fichiers versionnés et journaux
CI sans secret, sans données brutes DREES ni `PROJECT_PLAN.txt` ; le journal
d'un run d'échec du lot F, qui citait des textes DREES complets, et les
artefacts antérieurs ont été supprimés. Le détail readxl publié en artefact
ne garde plus qu'un extrait de 50 caractères, la longueur et un MD5.

- Dépôt rendu **public** (description et 16 topics conservés).
- Vitrine GitHub Pages (`site/index.html`, workflow `pages.yml`) : page
  d'accueil et les deux rapports seulement, vérifiés sans authentification
  (HTTP 200, fichiers identiques aux versions engagées, 12 et 7 figures
  intégrées, 35 formules MathML, ancres internes toutes résolues, rendu
  contrôlé par captures).
- Release **v1.0.0** : tag annoté sur `f609bc7` (CI verte, run
  49896196032), notes en anglais avec les limites scientifiques, les deux
  rapports HTML joints (MD5 identiques à la version engagée).

## Lot F - Publication contrôlée en dépôt privé et validation CI (16 décembre 2026)

Dépôt **privé** `Gaith2000korchid/social-professions-statistical-observatory`
(description et 16 topics configurés). Licence MIT pour le code original
(`LICENSE`, avec clause de périmètre excluant les données tierces) ;
attribution DREES dans `NOTICE.md` (jeu de données mis à jour le 29/10/2026,
licence non renseignée, régime du CRPA). Figure F20 redessinée à partir de
son CSV (`scripts/redraw_figure_f20.R`, CSV inchangé, sans Monte-Carlo).

Problèmes révélés par la CI Linux et corrigés :

| Run | Échec | Cause | Correction |
| --- | --- | --- | --- |
| 1 | comparaison readxl | 20 cellules de texte différentes (comptes seulement) | détail cellule par cellule ajouté |
| 2 | comparaison readxl | 16 sauts de ligne CRLF (le lecteur interne applique la normalisation XML 1.0, readxl garde le CR), 3 segments d'espace en texte enrichi supprimés par readxl, 1 cellule faite d'espaces lue vide par readxl ; aucune valeur numérique différente | classement par règles vérifiées sur les valeurs ; tout écart non expliqué échoue toujours |
| 3 | rendu des rapports | voie Quarto native : chemins d'images absolus lus comme relatifs par pandoc, 0 image intégrée (détecté par les contrôles de rendu) | chemins relatifs au document ; les deux voies testées |
| 5 | - | **succès** | - |

Résultats Linux (run vert) : restauration renv (67 binaires, aucune
compilation) ; téléchargement et SHA-256 vérifiés ; 8 sorties publiques et
16 sorties synthétiques et Monte-Carlo définitif identiques aux versions
engagées (tolérance 1e-8) ; tests statistiques 62 tests / 396 assertions et
tests de la base 5 / 27, 0 échec, 0 ignoré, 0 avertissement (calage avec
survey et icarus inclus) ; Monte-Carlo rapide 40 120 clés attendues, aucune
manquante ni dupliquée ; base SQLite idempotente, 12 contrôles, 866
comparaisons SQL/R sans écart ; deux rapports rendus (12 et 7 images
intégrées, 0 erreur).

## Lot E - Audit final et préparation de la publication (16 décembre 2026)

Statut : **audit terminé, publication préparée mais non exécutée** (aucun
commit, dépôt distant, push, tag, release ni GitHub Pages). Aucun nouveau
Monte-Carlo complet ; les résultats définitifs sont inchangés (seul le
libellé d'un contrôle de `mc_integrity_checks.csv` a été précisé).

Défauts réels corrigés (avec test lorsque c'est pertinent) :

| Défaut | Correction | Test |
| --- | --- | --- |
| `clusterExport()` cherchait `ctx` dans l'environnement global : échec reproduit quand le script est sourcé depuis un autre environnement | `envir = environment()` | `test-project.R` : tout `clusterExport` nomme son environnement |
| `run_all.R` sourçait les étapes dans un seul processus et ne vérifiait pas le Monte-Carlo | une étape = un processus `Rscript`, code de sortie vérifié, `verify_monte_carlo.R` avant la base | - |
| `verify_monte_carlo.R` ne contrôlait que les combinaisons présentes | clés attendues construites (1 003 000), doublons, identité des lignes communes, mode rapide | exécuté : 23/23 contrôles |
| `compare_sql_r()` confondait une clé absente d'un côté avec deux NA | drapeaux de présence, clés dupliquées comptées | `test-database.R` (2 tests négatifs) |
| Fusion des synthèses Monte-Carlo non testable | `merge_mc_summaries()` (erreur si doublon ou désaccord) ; la base exige des contrôles d'intégrité réussis | `test-database.R` |
| Documentation trompeuse : auxiliaires « jamais » issus de la cible, calage qui « élimine » le biais, données 2025 annoncées comme futures | reformulé : auxiliaires simulés à partir de l'effectif courant, biais empirique non distinguable de zéro (pas une preuve), classeur 2025 publié le 29/10/2026 et non exploité | relecture |
| CI : cache des fichiers bruts DREES, comparaison `git diff` exacte (fragile entre systèmes), Monte-Carlo rapide non vérifié, actions anciennes | cache supprimé, `ci/compare_outputs.R` (tolérance relative 1e-8, texte exact, NA seulement face à NA), vérification du mode rapide, checkout@v7, upload-artifact@v7 | `test-project.R` (comparateur) |
| Rapports : tableau d'anomalies en notation scientifique, en-têtes « Évolution.... », légende mi-anglaise, « section Section 10 », formule MNAR débordante, libellé « identical = 0 » ambigu | corrigés ; F20 (légende qui chevauche, figure du Monte-Carlo définitif) documentée sans être redessinée | captures Edge 1366 px |

Licence et réutilisation (vérifiées sur les pages officielles) : aucune
licence affichée par la DREES ; `notspecified` sur data.gouv.fr ; régime
par défaut du CRPA (L321-1, L322-1). Décision proposée et appliquée dans
`.gitignore` : ne plus versionner `data/processed/`,
`results/inventory/cell_comments.csv` et `results/tables/series_by_diploma.csv`
(copies cellule par cellule ou texte DREES), régénérés par le pipeline.
MIT est proposé pour le code seul ; **aucun fichier LICENSE créé** avant
l'accord de Gaith. Détail : `docs/data_reuse.md`.

Reproductibilité (copie isolée des 179 fichiers versionnables) :

* `renv::restore()` avec bibliothèque vide et cache désactivé : **échec**
  avec CRAN seul (`processx` 3.9.0 n'existe plus en binaire Windows,
  compilation impossible sans Rtools) ; **réussite** avec deux instantanés
  PPM datés (57 binaires, aucune compilation).
* Smart App Control a ensuite bloqué `survey.dll` dans la copie, puis aussi
  dans la bibliothèque du projet (ainsi que `processx`). Rien n'a été
  contourné. Conséquences sur cette machine : calage via `survey` et
  Monte-Carlo (même rapide) impossibles ; le test du mode rapide dans une
  copie sans résultats définitifs n'a pas pu être exécuté.
* Dans la copie : téléchargement et SHA-256, étapes 01-04, analyse publique,
  simulation de phase 5, base SQLite (idempotente, 866 comparaisons SQL/R
  sans écart), rendu des deux rapports : tous réussis. 13 fichiers de
  sortie comparés sont **identiques à l'octet près** aux originaux.
* Tests (projet, `SPSO_REQUIRE_DATA=1`) : 67 tests, 398 assertions, 397
  réussies, 1 échec, 2 erreurs, 0 ignoré, 0 avertissement ; les 3 problèmes
  viennent du blocage de `survey`. Plus tôt dans la journée, les 66 tests
  alors présents (415 assertions) passaient tous.

Publication préparée : `docs/publication.md` (description, topics,
exclusions, commandes du premier commit, release v1.0.0 conditionnée à la
CI, deux options GitHub Pages). 179 fichiers, 7,3 Mo.

## Lot D - Phases 8 et 9 : SQL, reproductibilité, rapports (16 décembre 2026)

Statut global : **phases 8 et 9 implémentées et exécutées localement**. La CI
GitHub est écrite, mais **elle n'a pas été exécutée sur GitHub** : il n'existe
ni dépôt distant ni commit. Le lot s'arrête avant la phase 10.

| Élément | Résultat | Preuve |
| --- | --- | --- |
| Base SQLite (DBI 1.4.0, RSQLite 3.54.1 depuis les binaires PPM) | 21 tables et 1 vue : `ref_*`, `pub_*` (données réelles et résultats R), `sim_*` (synthétique), `meta_*` ; clés primaires et étrangères, contraintes CHECK (statut ⇔ valeur, comptes ≥ 0, identifiants SYN-), index ; 6 statuts de valeur | `sql/schema.sql`, `R/database.R`, `results/database/table_row_counts.csv` |
| Requêtes SQL | 7 requêtes d'indicateurs (jointures, agrégations, CTE, fenêtres RANK, LAG, SUM OVER) ; 12 contrôles d'intégrité, 0 violation | `sql/indicators.sql`, `sql/quality_checks.sql`, `results/database/sql_quality_checks.csv` |
| Correspondance SQL/R | 11 comparaisons, 866 valeurs, 0 écart (différence max 5,7e-14) | `results/database/sql_vs_r_comparison.csv` |
| Idempotence | Reconstruction sur place et dans un fichier neuf : contenu identique (empreinte) | `results/database/idempotence.csv` |
| Tests | 63 tests, 403 assertions réussies, 0 échec, 0 erreur, 0 ignoré, 0 avertissement | `Rscript scripts/run_tests.R` |
| Points d'entrée | `run_all.R` (complet, `SPSO_FAST=1` écrit seulement dans `results/fast/`) ; `run_tests.R` (tests rapides) | `scripts/` |
| CI | `.github/workflows/ci.yml` (Ubuntu 24.04, 9 étapes, `SPSO_REQUIRE_DATA=1`, comparaison avec readxl) : **non exécutée** | `.github/workflows/ci.yml`, `ci/compare_readxl.R` |
| Rapports | `statistical_report.html` et `survey_methodology.html` rendus, autonomes (12 et 7 figures, 9 et 23 tableaux, 27 formules MathML, 0 référence non résolue) | `reports/`, `reports/render_checks.csv` |
| renv | Lock mis à jour (RSQLite, knitr, rmarkdown, etc.) ; `renv::status()` : « No issues found » | `renv.lock` |

Blocages : rmarkdown ne se charge pas (`htmltools.dll` bloquée par Smart App
Control). Les rapports sont donc rendus par `knitr::knit()` puis
`quarto render` sur le markdown produit, sans contourner aucune protection.
La comparaison avec readxl et la CI restent à exécuter sous Linux.

Correction en cours de lot : les nouvelles fonctions `run_quality_checks()`
et `run_indicator_queries()` de `R/database.R` masquaient la fonction
homonyme de la phase 3. Elles ont été renommées `db_*`, et un test vérifie
désormais l'absence de doublons de fonctions.

Non-régression des phases 1 à 5 : les scripts 01-04, l'analyse publique et
la simulation de phase 5 ont été réexécutés (codes de sortie 0). Sur 96
fichiers de sortie, 94 sont identiques bit à bit. Les deux autres sont
`limitations.md` (modifié volontairement) et `population_parameters.json`,
réécrit avec les paramètres de conception actuels. La population v1 et
`sim_monte_carlo.csv` sont inchangés.

## Lot C - Consolidation, phases 6 et 7 (16 décembre 2026)

Statut : **phases 6 et 7 implémentées, exécutées et testées**. Monte-Carlo
définitif : R = 500, B = 50, M = 10, n = 300. La seconde exécution, lancée
après les corrections, a duré 3,4 h et s'est terminée avec le code de
sortie 0.

| Contrôle (`scripts/verify_monte_carlo.R`) | Résultat |
| --- | --- |
| Paramètres, libellé « definitive » | conformes |
| Exhaustivité et unicité | 17 cibles par exécution, 500 réplications par scénario × méthode, 0 doublon, 0 erreur de réplication ; imputation : 7 méthodes dont `cc_unadjusted`, 500 réplications chacune |
| Raking | variance disponible dans 4 479 exécutions sur 4 500 (2 avant la correction de la tolérance) |
| Calage logit | 274 échecs du calage ponctuel ; variance dans 160 exécutions seulement : couverture non interprétable |
| Groupes régionaux sans répondant | 8 cas réplication × scénario à 40 % (7 DROM, 1 Normandie en MNAR), toutes méthodes : estimation 0 non informative, intervalle [0 ; 0] non valide, listés dans `results/tables/regional_zero_respondent_cases.csv` |

Principaux résultats sur le total des inscrits, en biais relatif :

- MAR : calage linéaire ≤ 0,04 % ; classes de réponse 1,0 à 4,6 % ;
  estimateur naïf 5 à 25 %.
- MNAR : calage linéaire 0,4 / 1,3 / 2,4 % (à 10 / 25 / 40 % de
  non-réponse).

Les variances ne sont pas validées. Sous MCAR et MAR, le rapport entre
variance estimée et variance empirique va de 0,68 à 0,87 pour le calage
linéaire, contre 0,98 en réponse complète, et les couvertures se situent
entre 0,87 et 0,94. Cet écart est cohérent avec la limite de la correction
de population finie sur la phase de réponse.

## Lot B - Consolidation du lot A, phases 4 et 5 (16 décembre 2026)

Statut global : **phases 4 et 5 implémentées, exécutées et testées**. Arrêt à
la fin de la phase 5, comme demandé. Les phases 6 à 10 ne sont pas commencées.

### Consolidation du lot A

| Point | Traitement | Preuve |
| --- | --- | --- |
| Cahier des charges | `PROJECT_PLAN.txt` lu ; ajouté au `.gitignore` (vérifié par `git check-ignore`) | `.gitignore` |
| C01 reformulée | Devenue **R01, reconstruction conditionnelle** sous hypothèse d'additivité, non confirmée par la DREES. Valeurs publiées conservées dans `value` ; reconstruction dans `value_reconstructed`, **non utilisée par défaut** (`pick_value(use_reconstructed = FALSE)`) | `R/corrections.R`, `results/quality/reconstructions_log.csv` |
| SHA-256 de référence | `config/sources.csv` conserve les empreintes de référence ; un téléchargement neuf qui diffère est refusé, mis de côté (`.mismatch`), et le pipeline s'arrête | `R/download.R`, test hors ligne dans `test-quality.R`, installation neuve simulée (copie sans fichiers bruts) : 2 fichiers conformes |
| Réutilisation des données | Aucune licence affichée (data.gouv.fr : `notspecified`) ; régime CRPA L321-1 / L322-1 documenté ; fichiers bruts non redistribués | `docs/data_reuse.md` |
| Secret statistique | Tests : aucune cellule « s. », « - » ou « n.d » ne reçoit de valeur, reconstruite ou imputée | `test-quality.R`, `test-series.R`, `test-indicators.R` |
| Smart App Control | Non contourné ; ggplot2 inutilisable (vctrs, S7 bloqués) → graphiques en R de base | `docs/environment.md`, `docs/limitations.md` |
| Lecteur xlsx interne | Conservé ; comparaison avec readxl prévue sous Linux lors de l'audit final | `docs/limitations.md` |

### Phase 4 - Analyse des données publiques

| Élément | Résultat | Preuve |
| --- | --- | --- |
| Séries longues 1967-2025 | Téléchargées et vérifiées (141 849 octets) ; 7 feuilles « Chrono » mises au format long (7 781 enregistrements), 10 ruptures de série documentées | `data/processed/series_longues_*.csv`, `docs/source_series_longues.md` |
| Contrôles des séries | Additivité 911/912 ; bornes 712/715 ; colonne 2024 = classeur 2024 pour les 64 effectifs ; 2 taux 2024 révisés entre millésimes | `results/quality/series_*.csv` |
| Indicateurs 2024 | 25 indicateurs, 661 lignes (effectifs, 1re année, sexe, régions, formations, statut, diplômés, réussite, interruptions, motifs, financement, VAE) | `results/tables/indicators_2024.csv` |
| Reproduction DREES | 45 chiffres du communiqué : 41 reproduits (12 extraits, 29 recalculés), 1 non reproduit (+0,2 % 2020-2023), 3 non calculables | `results/tables/drees_reproduction.csv` |
| Visualisations | 12 figures (R de base) avec leurs données CSV, + 1 figure de simulation | `results/figures/` |

### Phase 5 - Population synthétique et sondage

| Élément | Résultat | Preuve |
| --- | --- | --- |
| Population | 1 112 unités établissement × formation, 406 établissements fictifs, graine 20261216 ; 9/9 contrôles (marges publiées respectées, unicité, reproductibilité) | `data/synthetic/`, `results/tables/sim_population_checks.csv` |
| Plans | SRSWOR ; stratifié par diplôme avec allocations proportionnelle, de Neyman (auxiliaire) et égale ; n = 200 | `results/tables/sim_design_tables.csv` |
| Contrôles des échantillons | 36/36 (unicité, 0 < π ≤ 1, w = 1/π, tailles par strate, strates possibles, Σw = N_h, reproductibilité) | `results/tables/sim_sample_checks.csv` |
| Estimateurs | HT (total, moyenne), Hájek, ratio, proportion, variance et IC à 95 % | `R/survey_weights.R` |
| Évaluation | 1 000 échantillons par plan : biais relatifs < 0,6 % ; variance estimée / variance empirique entre 0,93 et 1,09 ; couverture 92,3-96,1 % | `results/metrics/sim_monte_carlo.csv` |
| Architecture | Colonnes `responded`, `w_nr`, `w_cal`, `w_final` prêtes pour les phases 6-7 (non implémentées) | `R/stratified_sampling.R` |

### Tests

`Rscript scripts/run_all.R` : pipeline complet exécuté (code de sortie 0), puis
**198 assertions réussies, 0 échec, 0 avertissement, 0 test ignoré** (39 tests
dans 7 fichiers). `renv::status()` : projet cohérent.

### Phases

| Phase | Statut |
| --- | --- |
| 1 - Environnement, dépôt, architecture | Partiellement validée : pas de dépôt distant ni de commit (en attente d'autorisation) ; LICENSE et CI non créés |
| 2 - Sources | Validée (2 sources, empreintes de référence) |
| 3 - Import, harmonisation, qualité | Validée (R01 reformulée) |
| 4 - Analyse des données publiques | Implémentée, exécutée, testée ; validation scientifique à faire par le superviseur |
| 5 - Population synthétique et sondage | Implémentée, exécutée, testée ; validation scientifique à faire par le superviseur |
| 6-10 | Voir les lots C et D ci-dessus |

## Lot A - Phases 1, 2 et 3 (16 décembre 2026)

| Élément | Résultat | Preuve |
| --- | --- | --- |
| Source officielle téléchargée | Fichier DREES « données Ecoles 2024 », 220 267 octets, SHA-256 `398d5377...ba2f` | `config/sources.csv` |
| Inventaire du classeur | 38 feuilles, 13 848 cellules non vides, 1 421 plages fusionnées, 20 formules, 1 commentaire | `results/inventory/sheet_inventory.csv` |
| Table nationale harmonisée | 4 727 enregistrements (TOTAL + 15 diplômes, 9 blocs) | `data/processed/ecoles2024_national_long.csv` |
| Table régionale harmonisée | 5 880 enregistrements (20 feuilles) | `data/processed/ecoles2024_regional_long.csv` |
| Contrôles qualité | 29 règles ; 5 826 évaluations ; 20 échecs (15 anomalies, 5 écarts mineurs) ; 51 particularités | `results/quality/` |
| Reconstruction | R01 (2 cellules), conditionnelle, colonne séparée, non utilisée par défaut | `results/quality/reconstructions_log.csv` |

Blocages persistants : Smart App Control (DLL bloquées, contournement exclu) ;
licence non précisée pour les fichiers DREES ; aucun commit ni dépôt distant
sans accord explicite.
