# Roadmap — Évolution progressive, 2027

**Proposition à valider** | Propriétaire : Steve Landry KOUOKAM NONO | Baseline : main @ d5a1925, 2025.

## Positionnement

Transformer le projet académique en étude de cas Data Analytics / Data Engineering démontrant la maîtrise de données ouvertes, de la qualité, de la statistique appliquée et du reporting, sans refaire les acquis. Le premier tour 2022 et les classeurs historiques restent le cœur du projet. Les travaux 2027 sont additionnels, traçables, neutres politiquement et agrégés.

## Jalons et critères d'acceptation

| Lot | Priorité | Livrable | Critère de sortie |
|---|---|---|---|
| E22-00 — Baseline | P0 | Audit, README, test indépendant | Constats prouvés et revue de la PR documentaire ; aucune modification R historique |
| E22-01 — Data Quality | P0 | Import V2 ou correction limitée, dictionnaire, mapping géographique, normalisation candidats, rapport qualité | 577 lignes électorales, 566 appariements uniques, 11 exclus justifiés pour analyses socio-éco, 0 doublon, 0 incohérence de totaux ; 12 candidats correctement identifiés |
| E22-02 — Reproductibilité | P0 | Lanceur depuis racine, renv, tests, CI minimale, manifeste de données et sorties distinctes | Clone vierge exécutable sans état RStudio ; versions et logs traçables ; tests verts |
| E22-03 — Participation et contexte | P1 | EDA enrichie, corrélations, modèles descriptifs de l'abstention, diagnostics | Variable cible et unité explicites ; N et données manquantes publiés ; résultats pondérés/non pondérés ; interprétation prudente et validation statistique |
| E22-04 — Typologie et espace | P1 | ACP socio-économique, clustering expérimental, cartes | Choix de variables justifié, pas de redondances mécaniques, stabilité des groupes, référentiel géographique compatible, cartes lisibles |
| E22-05 — Portfolio | P1 | Rapport analytique, fiche projet, 5–8 figures fortes et/ou dashboard léger | Narratif du problème à l'évaluation ; résultats quantifiés vérifiables ; modes d'exécution ; limites et sources |
| E22-06 — Extension temporelle | P2 | Second tour 2022, puis éventuellement 2017 | Validation séparée du périmètre, données définitives, clés/millésimes comparables, pas d'inférence de transferts individuels |

## Complément méthodologique V1.1 — à valider

Le [plan d’analyse enrichi](ANALYSIS_PLAN_V1.1.md) détaille les axes candidats, la comparaison contrôlée des ACP, l’extension optionnelle au grain bureau de vote, les modèles descriptifs et les critères de robustesse. Cette proposition ne modifie pas les décisions, statuts ni le périmètre de la baseline.

## Axes analytiques recommandés

| Axe | Question | Données et méthode | Preuve portfolio |
|---|---|---|---|
| Abstention territoriale | Comment varie la participation en fonction du contexte des circonscriptions ? | Données 2022, INSEE historique ; distributions, taux pondérés, quantiles, Pearson/Spearman selon pertinence | EDA avec carte, tailles d'échantillons et limites |
| Inégalités territoriales | Les zones aux niveaux de pauvreté ou d'emploi différents ont-elles des taux de participation différents ? | Indicateurs de revenus, chômage/emploi et diplômes ; régression descriptive multivariée, diagnostics et analyses de sensibilité | Tableau des coefficients avec intervalles, résidus et robustesse |
| Structure territoriale | Quelles dimensions socio-économiques résument la diversité des circonscriptions ? | ACP sur un ensemble non redondant (âge, emploi, éducation, logement, densité/ruralité), taux électoraux illustratifs | Variance, contributions, cos², visualisation propre |
| Typologie des territoires | Existe-t-il des groupes de circonscriptions similaires par leurs caractéristiques de contexte ? | K-means / clustering hiérarchique ; stabilité et silhouette ; comparaison descriptive des taux observés | Profils agrégés, non politiques et non individualisés |
| Géographie | Où se situent les contrastes et les concentrations de participation ? | Contours compatibles 2022, cartographie, autocorrélation spatiale (Moran) si justifiée | Cartes thématiques avec périmètre et échelle documentés |
| Dynamique T1-T2 (option) | Quels écarts de participation observe-t-on entre les deux tours ? | Résultats définitifs T2, jointure sur circonscriptions ; différences en points et agrégats | Comparaison avant/après scrutin, pas d'estimation des transferts de voix |
| Comparaison 2017-2022 (option) | Quels écarts territoriaux persistent à travers deux présidentielles ? | Résultats définitifs, géographies et millésimes compatibles ; comparaison de participation, pas de regroupements arbitraires de candidats | Panel spatial-temporel documenté |

Les premières analyses socio-économiques n'exigeront aucun téléchargement supplémentaire : le fichier INSEE historique contient déjà 122 indicateurs. L'ajout d'autres jeux de données doit être justifié par une question et non par le volume.

## Stratégie technique

- R reste la stack de référence pour conserver le travail 2025.
- Python peut compléter l'audit et la validation indépendante ; SQL/DuckDB ou Parquet peuvent être envisagés plus tard si une extension en granularité le justifie.
- Pour démontrer de véritables enjeux de volume, envisager les fichiers officiels par commune ou bureau de vote, mais seulement après stabilisation du cœur et si cela sert une question d'analyse territoriale légitime. Les unités spatiales ne se joignent pas naïvement.
- Pas de migration vers Spark, Databricks ou modèle IA complexe sans besoin démontré ; le fichier à 577 lignes ne le justifie pas.
- Les sources brutes historiques sont immuables. Les transformations et nouvelles sorties ont un emplacement/version distinct ; les anciennes figures ne sont pas écrasées.
- Toute analyse reste agrégée, descriptive ou scientifique ; pas de profilage individuel, de ciblage politique ou de causalité prétendue.

## Gouvernance et ordre d'exécution

Une branche et une PR par lot cohérent, revue avant fusion. Baseline historique conservée ; décision de clôture de la PR #1 et des branches redondantes à prendre séparément. Pas de nouvelle branche analytique avant acceptation de la documentation et choix du périmètre E22-01.

**Recommandation immédiate :** approuver E22-00 puis démarrer E22-01 et E22-02. Reporter le second tour, la comparaison 2017 et le dashboard tant que la jointure et les analyses de base ne sont pas validées.

## Résultat cible pour le CV (à utiliser seulement après réalisation)

« Développé et fiabilisé un pipeline d'analyse territoriale de données électorales et socio-économiques ouvertes (577 circonscriptions, 122 indicateurs INSEE), avec contrôles d'intégrité, analyse multivariée, visualisation géographique et documentation reproductible. »

Les technologies et les résultats effectivement réalisés devront être confirmés au terme des lots.
