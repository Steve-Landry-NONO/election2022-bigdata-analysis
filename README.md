# Élection présidentielle 2022 — Analyse de données électorales

**Étude territoriale de la participation électorale et exploration statistique des résultats du premier tour en France.**

Projet académique réalisé à l'ISTY (IATIC4, Big Data, année 2024–2025) par **Steve Landry KOUOKAM NONO**. Première version publiée sur GitHub entre avril et juin 2025 ; reprise progressive orientée portfolio en 2027, sans réécriture du travail historique.

## En bref

| Périmètre du fichier électoral | Valeur |
|---|---:|
| Circonscriptions | 577 |
| Candidats au premier tour | 12 |
| Inscrits | 48 747 876 |
| Votants | 35 923 707 |
| Abstentions | 12 824 169 |
| Taux d'abstention agrégé (abstentions / inscrits) | 26,31 % |
| Circonscriptions documentées par le fichier INSEE | 566 |
| Indicateurs dans le fichier INSEE (hors identifiants) | 122 |

Ces chiffres ont été recalculés à partir des fichiers Excel versionnés lors de l'audit du 1er janvier 2027. Ils décrivent les données sources, pas des résultats prédictifs.

## Problématique

Comment caractériser les différences de participation entre circonscriptions et, après contrôle de la qualité des données, étudier leurs associations avec des indicateurs de contexte socio-économique ?

L'unité d'observation est la circonscription législative : aucune observation individuelle, aucune inférence sur les électeurs pris isolément et aucune démarche de ciblage politique.

## Travaux historiques (2025)

- Importation de deux sources publiques et préparation d'un rapprochement par clé territoriale.
- Nettoyage initial, typage des variables, statistiques descriptives et exploration des données manquantes.
- Visualisation de distributions électorales, boxplots et matrices de corrélation.
- Analyse en composantes principales (ACP) centrée-réduite avec FactoMineR et factoextra : variance expliquée, cercle des corrélations, projections et biplot.
- Scripts exploratoires de régression linéaire et d'analyse socio-économique ciblée, **non validés de bout en bout**.
- 37 graphiques PNG et 4 artefacts d'ACP dans le dossier historique [results/](results/).

### Résultat historique vérifié : ACP électorale

![Variance expliquée de l'ACP électorale historique](results/variance_expliquee.png)

| Composante | Variance expliquée |
|---|---:|
| Dim. 1 | 26,00 % |
| Dim. 2 | 20,24 % |
| Dim. 3 | 12,34 % |
| Dim. 4 | 8,72 % |
| Dim. 5 | 7,41 % |

Les deux premières composantes cumulent **46,23 %** et les cinq premières **74,71 %** de variance expliquée. L'audit a reproduit numériquement le spectre des 50 variables électorales sur les 577 circonscriptions, à partir du fichier source. Cette ACP ne démontre donc pas une relation avec les indicateurs INSEE. Les variables de comptage et de taux redondantes devront être réexaminées avant toute nouvelle interprétation.

Autres visualisations historiques : [cercle des corrélations](results/cercle_variables.png), [biplot](results/biplot_pca.png), [distribution de l'abstention](results/hist_percent_abs_ins.png).

## Données et qualité

| Source | Fichier historique | Description |
|---|---|---|
| Ministère de l'Intérieur — [résultats définitifs T1 2022](https://www.data.gouv.fr/datasets/election-presidentielle-des-10-et-24-avril-2022-resultats-definitifs-du-1er-tour/) | [Résultats par circonscription](data/resultats-par-niveau-cirlg-t1-france-entiere.xlsx) | Participation et résultats des 12 candidats, 577 lignes |
| INSEE — [portraits des circonscriptions](https://www.insee.fr/fr/statistiques/6436476?sommaire=6436478) | [Indicateurs, millésime historique 2022](data/indic-stat-circonscriptions-legislatives-2022.xlsx) | 566 circonscriptions, démographie, emploi, diplômes, logement et revenus ; recensements 2018/2019 et COM, BPE 2020, Filosofi 2019 |

Le fichier INSEE versionné est conservé tel quel : la page officielle peut désormais proposer un autre millésime. Les nouvelles analyses doivent documenter la date de chaque indicateur et le périmètre disponible.

**État de validation (audit 2027).** Les fichiers sources sont intègres et les identités arithmétiques électorales ont été vérifiées sur les 577 lignes. L'ancienne concaténation des identifiants électoraux ne correspond pas au format INSEE (ex. `0101` contre `01001`). Une normalisation testée indépendamment établit 566 correspondances sur 577 ; les 11 circonscriptions des Français de l'étranger ne sont pas couvertes par ce fichier INSEE. La correction du pipeline R et la réexécution des modèles restent à réaliser. Voir le [rapport d'audit](docs/audit/AUDIT_2027-01-01.md).

## Organisation du dépôt

```text
data/                  Sources Excel historiques
R/
  import_cleaning.R    Import, nettoyage, tentative de jointure
  exploration.R        Analyse exploratoire et visualisations
  acp.R                ACP centrée-réduite et graphiques
  regression.R         Régressions expérimentales
  modif/               Variantes exploratoires
results/               Artefacts historiques conservés
docs/
  audit/              Audit et contrôle indépendant de la baseline
  ROADMAP.md           Trajectoire d'évolution proposée
```

## Environnement et reproductibilité

Stack historique : **R**, dplyr, readxl, readr, janitor, tidyverse, ggplot2, FactoMineR, factoextra, corrplot, ggcorrplot, broom et tidyr.

Le pipeline R n'est pas encore certifié exécutable depuis un clone vierge : les chemins relatifs ne sont pas homogènes et certaines étapes nécessitent des corrections. Aucune commande ne doit être interprétée comme une garantie de reproduction complète.

Contrôle indépendant en lecture seule des sources et de l'ACP historique :

```bash
git clone https://github.com/Steve-Landry-NONO/election2022-bigdata-analysis.git
cd election2022-bigdata-analysis
python -m pip install openpyxl numpy
python docs/audit/verify_baseline.py
```

Ce contrôle Python ne remplace pas le pipeline R : il vérifie ses entrées, la couverture de jointure théorique, les identités de comptage et les valeurs propres de l'ACP historique.

## Évolution proposée (non encore implémentée)

1. **Fiabilisation** — dictionnaire de données, clé géographique canonique, normalisation des 12 candidats, contrôles qualité, environnement R reproductible et tests.
2. **Analyse enrichie** — abstention et participation selon le contexte territorial, associations bivariées, régression multivariée avec diagnostics, ACP socio-économique et typologie exploratoire des territoires.
3. **Dimension géographique** — cartes des circonscriptions, mesure de l'autocorrélation spatiale, visualisations lisibles.
4. **Extension optionnelle** — second tour de 2022, comparaison à 2017 après validation des périmètres et des sources ; pas d'élargissement automatique du sujet.
5. **Portfolio** — rapport analytique documenté, visualisations sélectionnées, étude de cas reproductible et tableau de bord si sa valeur est démontrée.

Les nouvelles analyses seront versionnées et distinguées des résultats d'origine. Les associations statistiques agrégées ne démontrent ni causalité ni comportement individuel. [Roadmap détaillée](docs/ROADMAP.md).

## Auteur et crédits

**Steve Landry KOUOKAM NONO** — projet IATIC4, ISTY (2024–2025). [Profil GitHub](https://github.com/Steve-Landry-NONO).

Sources : Ministère de l'Intérieur et INSEE. Les conditions de réutilisation et la licence du code restent à documenter avant une distribution élargie.
