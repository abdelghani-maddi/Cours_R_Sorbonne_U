# Série 02 — Analyse multivariée et modélisation des données d’enquête

**M2 Sociologie — Parcours Évaluation et conseil — Sorbonne Université**

Cette série prolonge la [série 01](../serie-01-preparation-description/README.md) et la [série 01 bis sur les tableaux descriptifs](../serie-01-bis-tableaux-descriptifs/README.md). La préparation et la description des données sont supposées acquises. Il s’agit maintenant de construire une question, de choisir une méthode, d’en comprendre les résultats et de restituer une analyse argumentée.

Le fil conducteur est l’extrait de l’enquête *Histoire de vie* (Insee, 2003), mis à disposition dans `questionr` : 2 000 enquêtés et 20 variables. L’ACP utilise `swiss` pour disposer de plusieurs indicateurs quantitatifs. Ces données servent à apprendre les méthodes, non à établir des résultats représentatifs de la société contemporaine.

**Organisation : dix dossiers, 120 questions, environ 38 heures de travail autonome.** Les durées incluent lecture, essais, interprétation et contrôles ; elles sont indicatives. Les jours 01 à 05 portent sur la description multivariée ; les jours 06 à 09 sur les modèles ; le jour 10 réunit les deux démarches dans un dossier d’étude.

## Préparation

Ouvrir `Cours_R_Sorbonne_U.Rproj`, puis exécuter une fois `installation.R` à la racine du dépôt (si la série 01 n’a pas déjà été installée) et [l’installation complémentaire](installation.R) de la série 02 :

```r
source("tp/serie-02-analyse-multivariee/installation.R")
```

Les scripts sont à exécuter depuis la racine du projet (vérifier avec `getwd()`). Copier le fichier de travail dans `travaux/`. Les énoncés et corrigés ont les mêmes numéros ; les corrigés calculent les résultats sur les données effectivement chargées. Le fichier [outils.R](ressources/outils.R) fournit les fonctions communes de chargement, de préparation et d’export, sans dépendance d’un dossier de TP à l’autre.

## Programme

| Jour | Dossier | Questions | Durée indicative | Fichiers |
| --- | --- | ---: | --- | --- |
| 01 | Reprendre une enquête et préparer une analyse | 12 | 3 h | [Énoncé](enonces/01-enquete-projet.R) · [Corrigé](corriges/01-enquete-projet.R) |
| 02 | ACP : comprendre une projection | 12 | 4 h | [Énoncé](enonces/02-acp.R) · [Corrigé](corriges/02-acp.R) |
| 03 | AFC : analyser les profils d’un tableau croisé | 12 | 3 h 30 | [Énoncé](enonces/03-afc.R) · [Corrigé](corriges/03-afc.R) |
| 04 | ACM : construire un espace de pratiques culturelles et de loisirs | 12 | 4 h | [Énoncé](enonces/04-acm.R) · [Corrigé](corriges/04-acm.R) |
| 05 | ACM : variables supplémentaires et choix analytiques | 12 | 3 h 30 | [Énoncé](enonces/05-acm-robustesse.R) · [Corrigé](corriges/05-acm-robustesse.R) |
| 06 | Régression linéaire : une réponse quantitative | 12 | 3 h 30 | [Énoncé](enonces/06-regression-lineaire.R) · [Corrigé](corriges/06-regression-lineaire.R) |
| 07 | Régression logistique : probabilité, cote et odds ratio | 12 | 3 h 30 | [Énoncé](enonces/07-logistique-simple.R) · [Corrigé](corriges/07-logistique-simple.R) |
| 08 | Régression logistique multivariée : ajustement et comparaison | 12 | 4 h | [Énoncé](enonces/08-logistique-ajustee.R) · [Corrigé](corriges/08-logistique-ajustee.R) |
| 09 | Probabilités prédites, standardisation et interactions | 12 | 4 h | [Énoncé](enonces/09-interactions-predictions.R) · [Corrigé](corriges/09-interactions-predictions.R) |
| 10 | Dossier de synthèse : les pratiques de loisirs et leurs différenciations sociales | 12 | 5 h | [Énoncé](enonces/10-dossier-synthese.R) · [Corrigé](corriges/10-dossier-synthese.R) |

## Modalités de travail

- Lire les [repères méthodologiques](ressources/methodes.md) avant chaque dossier. Utiliser l’aide de R pour vérifier la syntaxe et les objets retournés.
- Traiter les questions dans l’ordre ; enregistrer son code et les contrôles d’effectifs, de modalités, de valeurs manquantes et de références. Les questions de rédaction appellent des réponses en français, fondées sur les résultats obtenus, dans les commentaires du script.
- Comparer ensuite au corrigé, qui fournit une démarche de calcul. Plusieurs solutions sont possibles. Les noms des axes, commentaires empiriques et limites doivent être explicités par l’étudiant, pas simplement copiés.
- Redémarrer R, exécuter son script depuis le début et contrôler que tous les fichiers se trouvent dans `resultats/serie-02/jNN/`.

## Repères pour contrôler les données

Dans la version documentée de `hdv2003`, on attend 2 000 lignes, 723 réponses « Oui » à sport, aucune valeur manquante sur les cinq pratiques retenues, 112 valeurs manquantes sur le niveau d’études et 5 sur les heures de télévision. Le modèle logistique complet utilise donc 1 888 personnes (les scripts vérifient les effectifs réellement chargés). La catégorie lecture de BD positive est peu fréquente : examiner ses contributions et sa stabilité. Source : [fiche descriptive du jeu de données](https://r-observatory.thecoatlessprofessor.com/datasets/questionr/hdv2003) et [description questionr](https://juba.github.io/questionr/reference/describe.html).

## Dossier final

Remettre `j10_nom.R`, le bilan des effectifs et des manquants, un tableau et une carte d’ACM, le tableau des OR avec IC et références, une figure de probabilités prédites, et une note de 500 à 700 mots. Voir [le jour 10](enonces/10-dossier-synthese.R) et la [grille de lecture](ressources/grille-dossier.md). Le dossier ne requiert ni Quarto, ni R Markdown, ni un fichier de données externe. Il n’est pas nécessaire d’ajouter une pondération : la documentation de `hdv2003` précise que le poids de cet extrait est pédagogique.

## Ressources

[Repères méthodologiques et syntaxe](ressources/methodes.md) · [Grille de lecture du dossier](ressources/grille-dossier.md) · [Données et documentation](ressources/donnees.md) · [Accueil des séries](../README.md) · [Accueil du cours](../../README.md)
