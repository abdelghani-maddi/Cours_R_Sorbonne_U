# Série 01 bis — Statistiques descriptives et tableaux d'analyse

**M2 Sociologie — Parcours Évaluation et conseil — Sorbonne Université**

À travailler après la [série 01](../serie-01-preparation-description/README.md) et avant la [série 02](../serie-02-analyse-multivariee/README.md). Les jours 8 à 10 de la série 01 donnent les bases de `gtsummary`. Ici, on approfondit la conception de tableaux pour une enquête, le choix des comparaisons, la quantification des écarts et l'édition de résultats utilisables dans un rapport professionnel ou un mémoire.

**10 journées, 100 questions corrigées, environ 40 heures.** Les durées sont indicatives ; elles incluent recherche dans l'aide, vérification, interprétation et relecture des exports. Les questions ne sont pas un catalogue exhaustif de toutes les API : les tableaux de modèles, de survie et les méthodes expérimentales spécialisées sont hors du périmètre obligatoire.

## Installation

Ouvrir `Cours_R_Sorbonne_U.Rproj` à la racine du dépôt. Exécuter une fois `installation.R` (si ce n'est pas déjà fait) puis :

```r
source("tp/serie-01-bis-tableaux-descriptifs/installation.R")
```

Travailler depuis la racine du projet. Copier l'énoncé dans `travaux/` (nom conseillé `s01bis_j01_nom.R`, etc.). Les objets de départ sont recréés dans chaque script par [outils.R](ressources/outils.R) ; les sorties vont dans `resultats/serie-01-bis/jNN/`. Le dossier de synthèse utilise le jeu réel `hdv2003` de `questionr`.

## Programme

| Jour | Dossier | Durée | Travail | Fichiers |
| --- | --- | --- | --- | --- |
| 01 | Construire un tableau à partir d'une question sociologique | 3 h 30 | Types explicites, statistiques, quartiles, effectifs valides, tableaux larges, contrôles et restitution. | [Énoncé](enonces/01-plan-tableau.R) · [Corrigé](corriges/01-plan-tableau.R) |
| 02 | Dénominateurs, données manquantes, réponses multiples et Likert | 4 h | Non-réponse vs non-coché, pourcentages de personnes et de mentions, modalités ordinales, IC. | [Énoncé](enonces/02-denominateurs-multiples.R) · [Corrigé](corriges/02-denominateurs-multiples.R) |
| 03 | Tableaux croisés : profils et association | 4 h | Effectifs, pourcentages lignes/colonnes/cellules, marges, khi-deux, Fisher, résidus et V de Cramér. | [Énoncé](enonces/03-croisements.R) · [Corrigé](corriges/03-croisements.R) |
| 04 | Choisir un test de comparaison | 4 h | Welch, Student, Wilcoxon, ANOVA, Kruskal-Wallis, tests globaux et post-hoc. | [Énoncé](enonces/04-tests-deux-et-plus.R) · [Corrigé](corriges/04-tests-deux-et-plus.R) |
| 05 | Incertitude, différences, tailles d'effet et multiplicité | 4 h | IC, écarts de moyennes/proportions, SMD, OR, Holm et BH. | [Énoncé](enonces/05-ic-tailles-effet.R) · [Corrigé](corriges/05-ic-tailles-effet.R) |
| 06 | Dépendance des observations et stratification | 3 h 30 | Avant/après, tests appariés, McNemar, sous-populations et tableaux stratifiés. | [Énoncé](enonces/06-appariement-stratification.R) · [Corrigé](corriges/06-appariement-stratification.R) |
| 07 | Enquêtes pondérées et plans de sondage | 4 h | Poids, effectifs bruts, grappes, strates, IC et tests ajustés au plan. | [Énoncé](enonces/07-ponderations.R) · [Corrigé](corriges/07-ponderations.R) |
| 08 | Statistiques personnalisées et tableaux complexes | 4 h | tbl_continuous, add_stat, tbl_custom_summary, assemblage, fonctions réutilisables. | [Énoncé](enonces/08-statistiques-personnalisees.R) · [Corrigé](corriges/08-statistiques-personnalisees.R) |
| 09 | Esthétique, lisibilité et exports | 4 h | Thèmes français, en-têtes, notes, formats, gt, Word, Excel et HTML. | [Énoncé](enonces/09-esthetique-exports.R) · [Corrigé](corriges/09-esthetique-exports.R) |
| 10 | Dossier appliqué : pratiques sportives et différenciations sociales | 5 h | Étude sur Histoire de vie 2003 ; tableaux complets, contrôles, note de 500–700 mots. | [Énoncé](enonces/10-dossier-enquete.R) · [Corrigé](corriges/10-dossier-enquete.R) |

## Comment travailler

1. Lire le [guide méthodologique](ressources/guide.md) et identifier la question, l'unité d'observation et le dénominateur.
2. Construire une première version sans p-values ; documenter les variables, les NA et les choix de statistiques.
3. Vérifier au moins deux cellules avec un calcul direct ; pour un test, contrôler les données réellement utilisées et l'hypothèse testée.
4. Ajouter les estimations d'écart et l'incertitude lorsque cela répond à la question. Expliquer les unités, le sens de soustraction, les éventuelles corrections et les limites.
5. Mettre en forme et exporter. Comparer les résultats numériques non arrondis aux tableaux destinés au lecteur. Rédiger les interprétations dans les commentaires.
6. Redémarrer R et réexécuter le script. Consulter le corrigé seulement après un premier essai ; une réponse copiée sans compréhension ne valide pas le TP.

## Dossier final

Le jour 10 produit quatre tableaux à partir de l'extrait *Histoire de vie* (Insee, 2003), un fichier de contrôle numérique, une version Word éditable, les exports HTML, les objets RDS, le bilan des manquants et une note de 500 à 700 mots. L'analyse est non pondérée et descriptive : pas d'inférence nationale ni de conclusion causale. Il prépare les questions de modélisation de la série 02.

Voir [grille d'évaluation indicative](ressources/grille-dossier.md).

## Ressources

[Guide et répertoire des fonctions](ressources/guide.md) · [Données et dictionnaire](ressources/donnees.md) · [Galerie officielle gtsummary](https://www.danieldsjoberg.com/gtsummary/articles/gallery.html) · [Référence des fonctions](https://www.danieldsjoberg.com/gtsummary/reference/index.html) · [Accueil des séries](../README.md) · [Accueil du cours](../../README.md)
