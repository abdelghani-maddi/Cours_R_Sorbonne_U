# Données et dictionnaire

## Données simulées des jours 01 à 09

`enquete_01bis()` (dans [outils.R](outils.R)) crée 720 observations fictives avec une graine fixe (742). Une ligne représente un répondant adulte. Le fichier ne contient aucune donnée personnelle réelle. Les distributions et associations sont fabriquées pour apprendre les méthodes ; elles ne décrivent aucune population réelle. Une seconde simulation, indépendante, est construite au jour 06 pour travailler les mesures appariées.

| Variable | Nature et unité |
| --- | --- |
| id | Clé unique de personne fictive |
| sexe | Facteur Femmes/Hommes (simulation à deux modalités) |
| age, groupe | Âge en années, classes 18–39, 40–59, 60–79 |
| niveau | Secondaire, Supérieur court, Supérieur long |
| statut | En emploi, Sans emploi, Retraite (situation simulée indépendamment de plusieurs caractéristiques ; ne pas en déduire une distribution réelle) |
| zone | Centre, Périphérie, Rural |
| sport, culture | Indicateurs 0/1 d'une pratique fictive ; 1 = oui |
| heures | Heures hebdomadaires de loisirs |
| depenses | Dépenses mensuelles fictives de loisirs en euros |
| satisfaction, acces | Deux items Likert à cinq modalités ordonnées |
| motif_cout, motif_temps, motif_distance | Réponses multiples : 0 = non coché, 1 = coché, NA = question non répondue |
| strate, grappe, poids | Plan fictif (3 strates, 60 grappes, 12 observations par grappe) ; poids positifs d'expansion simulés uniquement pour apprendre les méthodes |

Les manquants sont introduits volontairement : 24 pour sport, 32 pour heures, 46 pour dépenses, 18 pour satisfaction, 45 non-répondants pour chacun des trois motifs (les mêmes personnes). Les manquants ne sont pas des réponses négatives. Vérifier les chiffres avec les scripts.

## Dossier 10 : données réelles

Le jeu `hdv2003` est un extrait de 2 000 personnes et 20 variables issu de l'enquête *Histoire de vie* de l'Insee, 2003. Charger avec :

```r
data("hdv2003", package = "questionr")
```

Lire [la documentation questionr](https://juba.github.io/questionr/reference/hdv2003.html) et [l'enquête Insee](https://www.insee.fr/fr/statistiques/2532244). Les analyses sont non pondérées, sur l'extrait ; les poids fournis sont pédagogiques. Le millésime doit être indiqué. Les variables communes avec la série 02 sont décrites dans [sa fiche de données](../../serie-02-analyse-multivariee/ressources/donnees.md).

[Programme](../README.md)
