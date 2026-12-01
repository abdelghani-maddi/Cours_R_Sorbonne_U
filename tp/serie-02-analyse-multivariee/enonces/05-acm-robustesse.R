# Série 02 — Jour 05
# ACM : variables supplémentaires et choix analytiques
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j05_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Une variable supplémentaire est projetée après construction de l'espace : elle n'intervient pas dans la définition des axes. Cela permet d'étudier les caractéristiques sociales des individus sans les intégrer d'emblée à la géométrie des pratiques. Pour comparer deux analyses, distinguer la modification des variables et celle des individus. Les axes peuvent changer de signe, d'ordre ou de direction.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j05"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Définir les cinq pratiques actives et les trois caractéristiques supplémentaires âge, sexe, niveau d’études. Comparer les effectifs complets pour les deux ensembles.
# Votre code et votre interprétation :

# Q02. Sur les mêmes individus, former le tableau actif et ajouter les trois variables supplémentaires. Vérifier types et ordre des colonnes.
# Votre code et votre interprétation :

# Q03. Estimer deux ACM, avec et sans variables supplémentaires, sur le même échantillon. Comparer les valeurs propres.
# Votre code et votre interprétation :

# Q04. Comparer les coordonnées individuelles en tenant compte du signe et de l’éventuel échange des axes. Interpréter la matrice.
# Votre code et votre interprétation :

# Q05. Extraire les corrélations de l’âge supplémentaire avec les axes. Pourquoi ne figure-t-il pas parmi les contributions actives ?
# Votre code et votre interprétation :

# Q06. Extraire les coordonnées des modalités supplémentaires de sexe et niveau d’études. Exporter leur carte.
# Votre code et votre interprétation :

# Q07. Calculer, par groupe de sexe, l’effectif et la moyenne du score sur l’axe 1. Comparer les résultats aux positions supplémentaires sans supposer la même échelle.
# Votre code et votre interprétation :

# Q08. Refaire l’ACM sans la variable cuisine, mais sans changer les individus. Comparer les valeurs propres et les corrélations absolues entre axes.
# Votre code et votre interprétation :

# Q09. Repérer les individus pour lesquels la position relative sur le premier axe change le plus, après alignement du signe. Si l’axe 1 ne correspond plus, le signaler.
# Votre code et votre interprétation :

# Q10. Comparer l’ACM des cas complets actifs à celle des cas complets avec supplémentaires. Quelle décision fait changer la population ?
# Votre code et votre interprétation :

# Q11. Tester une stratégie alternative : conserver les valeurs manquantes des variables actives comme modalité explicite. Quantifier les NA avant de l’appliquer. Pourquoi n’est-ce pas de l’imputation ?
# Votre code et votre interprétation :

# Q12. Produire un tableau des variantes et une recommandation motivée. Distinguer variables actives, supplémentaires et traitement des manquants.
# Votre code et votre interprétation :
