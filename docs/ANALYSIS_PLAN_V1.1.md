# ELECTION DATA LAB 2027 — Plan d'analyse enrichi (proposition V1.1)

Date : 1er janvier 2027 | Rattachement : E22-00, PR #3 | Statut : **proposition à valider**, aucune analyse nouvelle exécutée.

## 1. Objet et principes

La feuille de route V1.0 demeure le socle. Ce complément transforme les pistes d'un document pédagogique fourni par le propriétaire en hypothèses et protocoles indépendants, puis les prolonge. Le document original n'est ni redistribué ni reproduit dans ce dépôt public ; attribution bibliographique détaillée à valider avant publication de résultats comparatifs. Aucun résultat de cette référence n'est présenté comme un résultat du projet.

Question directrice : **comment la granularité, la pondération, les transformations statistiques et le contexte territorial influencent-ils la description des résultats électoraux agrégés du premier tour de 2022 ?**

Les analyses restent scientifiques, descriptives, agrégées et politiquement neutres. Les données ne permettent pas d'identifier les comportements individuels, d'établir des causalités ni d'estimer des transferts de voix à partir de résultats agrégés. Aucun ciblage d'électeurs.

## 2. Socle de données : décision par niveau d'analyse

| ID | Niveau | Source / périmètre | Décision proposée |
|---|---|---|---|
| D1 | Circonscription | Résultats définitifs T1 2022 ; historique 577 lignes | Obligatoire : conserver source et résultats 2025 |
| D2 | Circonscription | INSEE historique, 566 territoires × 122 indicateurs | Obligatoire : E22-01, couverture testée 566/577 |
| D3 | Bureau de vote | Fichier officiel T1 France entière | Extension prioritaire à qualifier après socle ; pas de jointure INSEE par bureau |
| D4 | Bureau -> circonscription | Table de correspondance historique à valider ; clé électorale à vérifier dans D3 | Obligatoire si D3 est accepté : cardinalités, périmètres, totaux réconciliés |
| D5 | Géométrie | Fond cartographique compatible 2022 | Option pour analyse spatiale de circonscriptions |
| D6 | Territoire / date | Variables de variation population, équipements, mobilité et autres millésimes antérieurs au scrutin | Seulement si question non résolue par D2 ; documenter temporalité et clés |
| D7 | Tour / année | T2 2022, puis éventuellement 2017 définitif | E22-06 optionnel |

Le fichier officiel T1 par bureau existe en XLSX (31,9 Mo) et TXT (34,8 Mo), mais n'est pas encore récupéré ou contrôlé. On ne promet pas le nombre de bureaux avant l'audit de sa version exacte. Le passage au grain bureau constitue une extension du projet, et non une raison de refaire la baseline.

Sources à qualifier :
- [Ministère de l'Intérieur, T1 définitif France entière](https://www.data.gouv.fr/datasets/election-presidentielle-des-10-et-24-avril-2022-resultats-definitifs-du-1er-tour/).
- [INSEE, portraits des circonscriptions et table de correspondance bureaux/circonscriptions](https://www.insee.fr/fr/statistiques/6436478) : vérifier le millésime et archiver le fichier utilisé.
- [INSEE, Base permanente des équipements](https://www.insee.fr/fr/metadonnees/source/serie/s1161?debut=0) : le millésime 2022 n'a pas été diffusé. Le classeur INSEE historique contient déjà des variables BPE 2020 ; privilégier ce millésime, ou justifier une autre source antérieure.
- [Ministère de l'Intérieur, T2 définitif 2022](https://www.data.gouv.fr/datasets/election-presidentielle-des-10-et-24-avril-2022-resultats-definitifs-du-2nd-tour) : option.

## 3. Registre des axes d'analyse

| ID | Axe | Question / méthode de référence | Livrable de preuve | Priorité |
|---|---|---|---|---|
| AA-01 | Granularité et qualité | Distribution des tailles, anomalies, bureaux sans inscrits, réconciliation des sommes bureau/circo ; traçabilité du mapping | Rapport qualité, couverture, tests | P0 pour circo ; P1 pour bureau |
| AA-02 | Participation et composition | 15 modalités exclusives sur les inscrits (abstention, blancs, nuls, 12 candidats) ; dénominateurs explicites ; votes exprimés pour résultats candidats selon besoin | Matrice de composition contrôlée et EDA nationale | P0/P1 |
| AA-03 | Effet de pondération | Comparer moyennes, dispersions, covariances par unité et pondérées par inscrits ; traiter les poids nuls et observations influentes | Tableau A/B, graphiques et estimands | P1 |
| AA-04 | ACP électorale comparative | ACP centrée vs centrée-réduite ; avec/sans pondération, sur mêmes variables et population avant changement d'échelle | Benchmark contrôlé, spectres, contributions, cos², stabilité | P1 |
| AA-05 | Sensibilité territoriale | France entière vs métropole ; DROM, COM et Français de l'étranger en projection illustrative si approprié | Comparaison des sous-espaces et groupes territoriaux ; effectifs et couverture | P1 |
| AA-06 | ACP socio-économique | Variables actives INSEE nettoyées, standardisées et documentées ; axes urbanisation, ressources, âge à tester, pas à imposer ; traitement des manquants | ACP interprétable, analyse de sensibilité, dictionnaire | P1 |
| AA-07 | Projection croisée | Ajuster séparément les espaces électoral et INSEE ; joindre les scores au même grain ; examiner associations entre dimensions et variables supplémentaires | Matrice de corrélations entre axes, biplot et effectifs | P1 |
| AA-08 | Modèles explicatifs descriptifs | Abstention en priorité, puis autres modalités agrégées selon critères définis ; comparer variables directes, PCR, Ridge/Elastic Net ; diagnostics, validation géographique | Tableau coefficients/intervalles, R² train/test, MAE/RMSE, résidus | P1 ; suite conditionnelle |
| AA-09 | Facteurs non couverts | Examiner ce que les modèles ne décrivent pas : variation de population, structure résidentielle, mobilité, effets spatiaux ; aucune causalité | Rapport des résidus et hypothèses non démontrées | P1/P2 |
| AA-10 | Hétérogénéité interne | Si D3 et D4 validées : décomposer la variation des taux entre et au sein des circonscriptions ; mesurer sensibilité à l'échelle | Décomposition de variance pondérée, cas anonymes/agrégés | P1 |
| AA-11 | Diversité et concentration | Sur exprimés : entropie normalisée, concentration, écart entre les deux premiers scores ; comparer aux taux de participation, sans profilage | Distributions et cartes agrégées | P2 |
| AA-12 | Typologie socio-économique | Clustering des variables INSEE, sélection de K, silhouette, stabilité (ré-échantillonnage), taux électoraux uniquement illustratifs | Profils socio-économiques agrégés et métriques | P2 |
| AA-13 | Structure spatiale | Autocorrélation (Moran) des résultats et résidus agrégés, matrice de voisinage documentée, comparaison des modèles avec validation spatiale | Cartographie et diagnostics | P2 |
| AA-14 | Robustesse dans le temps | Si E22-06 autorisé : comparer participation T1/T2 puis 2017/2022, sans déduire le comportement de votants individuels | Comparaison en points et périmètre harmonisé | P2 |

Aucun axe n'est une conclusion scientifique au stade de la proposition. Les axes utilisent d'abord D1 et D2 ; AA-10 et une partie d'AA-01/03/04 nécessitent D3–D4. Les axes géographiques, de granularité et temporels dépendent de la qualité des référentiels.

## 4. Protocole comparatif ACP (AA-03 à AA-07)

### 4.1 Définir les variables et l'estimand

- Historique : ACP centrée-réduite de 50 variables électorales sur 577 circonscriptions, résultats conservés et vérifiés ; comptes et taux mécaniquement liés, donc baseline distincte.
- Nouvelle matrice de 15 parts sur inscrits : sommes égales à 1 (à la précision du calcul), une modalité par observation et pas de redondance de comptages. Recalculer les parts directement à partir de comptes entiers.
- Taux candidats sur exprimés : autre question et autre dénominateur, ne jamais confondre. Traiter les dénominateurs nuls avec exclusion justifiée, pas de division par zéro.
- Pondérer par inscrits mesure la représentation des unités en fonction de leur taille électorale. Une moyenne pondérée des parts sur inscrits égale la part nationale si le périmètre est complet. Une ACP non pondérée étudie les unités territoriales chacune au même poids ; elle répond à une autre question. Pour taux sur exprimés, utiliser le poids exprimés si l'estimand est le vote agrégé.
- Les 15 parts sont compositionnelles (contrainte de somme) : une dimension est structurellement redondante, et certaines corrélations peuvent être mécaniques. Étudier une analyse de sensibilité via transformations log-ratio (ILR/CLR) seulement avec traitement transparent des zéros ; documenter les conséquences.

### 4.2 Matrice expérimentale

| Expérience | Grain | Variables | Standardisation | Pondération | Périmètre |
|---|---|---|---|---|---|
| B00 | Circo | 50 historiques | Oui | Non | France entière, figée |
| B01 | Circo | 15 parts inscrits | Non | Non | Même périmètre D1 |
| B02 | Circo | 15 parts inscrits | Non | Inscrits | Identique B01 |
| B03 | Circo | 15 parts inscrits | Oui | Non | Identique B01 |
| B04 | Circo | 15 parts inscrits | Oui | Inscrits | Identique B01 |
| B05–08 | Bureau | 15 parts inscrits | Non/oui | Non/inscrits | D3 admissible ; rapport des exclusions |
| B09 | Circo ou bureau | Même matrice que meilleure expérience descriptive | Fixée | Fixée | Métropole active, autres territoires en projection illustrative |
| S01 | Circo | INSEE sélection justifiée | Oui | Non | Territoires éligibles, métropole si sensibilité |
| S02 | Circo | Même ensemble INSEE | Oui | Alternative justifiée | Périmètre identique S01 |

Axes à comparer : variance cumulée, interprétabilité, contributions, cos², reconstruction, stabilité face aux exclusions, concordance des sous-espaces (signes d'axes arbitraires ; alignement/Procrustes si justifié). Toutes les variantes ne sont pas directement comparables : garder fixes les variables et observations lors de chaque contraste, puis documenter les changements de grain. Pour B09, projection avec le centre, l'échelle et les rotations estimés sur les observations actives ; les exclus ne sont pas entraînés avec le modèle.

Pour projeter les scores électoraux au grain circonscription à partir du grain bureau, agréger les comptes puis recalculer les parts, appliquer les paramètres de l'ACP électorale fixée, et joindre aux scores INSEE uniquement sur une clé/couverture validées. Ne pas dupliquer une ligne INSEE pour chacun de ses bureaux et traiter ces duplications comme observations indépendantes.

### 4.3 Critères de robustesse

Prédéfinir les traitements de valeurs manquantes, variables constantes et familles redondantes. Comparer sous-populations et choix de variables avant interprétation. L'urbanisation, les ressources et l'âge sont des hypothèses de lecture, pas des labels imposés aux axes. L'ordre des axes dépend de l'ensemble de variables et du prétraitement. Plus de variance expliquée ne signifie pas automatiquement une meilleure analyse.

## 5. Protocole de modélisation (AA-08 et AA-09)

1. Cible principale : proportion d'abstentions sur inscrits par circonscription ; baseline intercept/moyenne pondérée, OLS descriptif ; comparer approche binomiale/quasi-binomiale si appropriée (dispersion, dénominateurs).
2. Comparer un petit ensemble de prédicteurs justifiés, l'ACP suivie de régression (PCR) et Ridge/Elastic Net. N'utiliser des modèles non linéaires qu'en extension comparative justifiée par une amélioration mesurée.
3. Si étude des autres modalités, comparer modèles descriptifs cohérents ; les 15 parts ne sont pas indépendantes et doivent totaliser 100 %. Une approche compositionnelle/multinomiale agrégée est une extension possible. Ne pas prédire une modalité à partir des autres qui la déterminent algébriquement.
4. Rapport modèle : n par cible/périmètre, transformations, unités, coefficients ou effets, intervalles, diagnostics de résidus, VIF ou colinéarité, hétéroscédasticité, observations influentes, tests multiples si comparaisons exploratoires.
5. Pour toute revendication prédictive, validation groupée géographiquement (p. ex. départements ou blocs), tous les prétraitements, imputations, choix de composantes et hyperparamètres effectués dans les folds d'entraînement ; définir métriques selon estimand. Rapporter séparément R² ajusté sur entraînement, R² hors échantillon, MAE et RMSE en points de pourcentage et variabilité entre folds. Les performances hors échantillon peuvent être inférieures, voire négatives pour R².
6. Cartographier ou étudier les résidus agrégés avec précaution, chercher les associations encore non décrites sans chercher à maximiser R² par accumulation de variables. L'absence de relation dans le modèle choisi ne prouve pas l'absence de relation réelle ; les indicateurs proches restent des approximations.
7. Test de cohérence : aucune fuite de cible (notamment participation = 1 - abstention) ; aucun résultat individuel déduit des circonscriptions, aucune interprétation causale ou opérationnelle de ciblage politique.

## 6. Jalons révisés proposés (sans changement de statut)

| Lot | Ajout V1.1 | Critère avant passage |
|---|---|---|
| E22-00 | Ajouter ce plan dans la PR documentaire | Validation par le propriétaire |
| E22-01 | AA-01/02 niveau circo : identités, clés et composition | 577, 566 appariements uniques, 11 non couverts justifiés, comptes réconciliés |
| E22-02 | Tests et environnement ; étude d'admissibilité de D3/D4 distincte | Pipeline depuis clone propre ; import bureau éventuellement proposé comme décision |
| E22-03A | AA-03/04/05 au grain disponible | Matrice d'expériences versionnée ; résultats réellement reproductibles |
| E22-03B | AA-06/07/08/09 | Rapport indépendant, diagnostics et limites ; résultats INSEE validés |
| E22-04 | AA-10/11/12/13 selon données et choix explicite | Preuve statistique, géographie compatible, stabilité |
| E22-05 | Rapport, fiche CV, package de reproductibilité | 5–8 visuels choisis, comparaison des démarches et interprétation honnête |
| E22-06 | AA-14 | Décision séparée ; résultats définitifs, géographies et temporalité validées |

## 7. Critères d'acceptation transversaux

- Chaque analyse : question, dataset versionné, grain, dénominateur, périmètre, données manquantes, paramètres, métrique et limites.
- Toutes sorties nouvelles séparées des historiques ; sources brutes non écrasées.
- Pas de conclusions fondées sur la référence sans reproduction indépendante. Les chiffres de référence et nos chiffres restent distincts.
- R reste la chaîne historique ; Python peut vérifier indépendamment, SQL/Parquet se justifient seulement pour des besoins analytiques mesurés. Pas de Spark ni IA complexe par effet de mode.
- Transparence : corrélation agrégée ≠ causalité ni comportement individuel ; visualisation neutre et respect des différences territoriales.

**Décision demandée :** accepter le plan comme liste d'axes candidats, autoriser E22-01/E22-02 lorsque E22-00 est validé, autoriser séparément l'extension bureau de vote D3/D4 et les lots optionnels. Aucun développement ni téléchargement de données supplémentaires n'a été exécuté dans cette phase.
