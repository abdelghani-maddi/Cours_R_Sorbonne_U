# Série 02 — Jour 02
# ACP : comprendre une projection
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j02_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# L'ACP résume des variables quantitatives corrélées en axes orthogonaux. La première composante maximise la variance des scores projetés ; la suivante maximise la variance résiduelle sous contrainte d'orthogonalité. Sur des échelles différentes, centrer-réduire évite que l'unité de mesure domine. Les coordonnées des variables (corrélations avec les axes) ne sont pas simplement les coefficients de rotation. Le signe d'un axe est arbitraire.
# Données swiss : 47 unités régionales suisses de 1888, six indicateurs ; on ne déduit rien sur les comportements individuels.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- datasets::swiss
out <- "resultats/serie-02/j02"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Examiner la documentation, les échelles, les valeurs manquantes et l’unité d’observation. Ne pas traiter les régions comme des individus.
# Votre code et votre interprétation :

# Q02. Calculer la matrice des corrélations. Identifier les deux variables les plus fortement corrélées en valeur absolue (hors diagonale).
# Votre code et votre interprétation :

# Q03. Centrer-réduire les variables et vérifier moyennes proches de zéro et écarts-types proches de un. Expliquer pourquoi ce choix change la métrique.
# Votre code et votre interprétation :

# Q04. Estimer l’ACP avec prcomp(scale. = TRUE). Retrouver la variance totale standardisée via les valeurs propres.
# Votre code et votre interprétation :

# Q05. Calculer les parts de variance et leur cumul ; exporter un graphique des valeurs propres. Combien d’axes garder si l’on veut au moins 70 % ? Pourquoi ce seuil est-il conventionnel ?
# Votre code et votre interprétation :

# Q06. Reconstituer manuellement les scores du premier axe par multiplication matricielle. Vérifier la concordance avec acp$x.
# Votre code et votre interprétation :

# Q07. Calculer les corrélations variables-axes et les comparer aux rotations multipliées par les écarts-types des composantes.
# Votre code et votre interprétation :

# Q08. Tracer le cercle des corrélations avec les deux premiers axes. Donner deux oppositions ou rapprochements en s’appuyant sur les coordonnées.
# Votre code et votre interprétation :

# Q09. Calculer les contributions des variables (100 × rotation²) et leurs cos² sur le plan. Distinguer construction de l’axe et qualité de représentation.
# Votre code et votre interprétation :

# Q10. Tracer les régions et identifier celles aux coordonnées extrêmes. Calculer leurs cos² sur le plan (distance projetée / distance totale).
# Votre code et votre interprétation :

# Q11. Refaire sans réduction. Comparer les parts de variance, les corrélations des scores et les écarts-types initiaux. Ne pas comparer directement des signes arbitraires.
# Votre code et votre interprétation :

# Q12. Exporter un tableau d’aide à l’interprétation et rédiger trois phrases : axe 1, axe 2, limite de l’analyse.
# Votre code et votre interprétation :
