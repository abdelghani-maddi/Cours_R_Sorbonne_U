# SERIE 01 BIS — JOUR 06 — Dépendance des observations et stratification
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 3 h 30. À rendre : tableau avant/après, tests appariés et tableaux stratifiés.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j06"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Créer un jeu fictif avant/après avec le même id et deux mesures, puis identifier l'unité d'observation et la clé.
# Votre code, vérification et interprétation :

# Q02. Passer les mesures en long. Vérifier clé id × temps et cas complets appariés pour la mesure continue.
# Votre code, vérification et interprétation :

# Q03. Décrire les mesures avec tbl_summary, puis décrire les changements individuels. Pourquoi deux moyennes ne donnent-elles pas la dispersion des changements ?
# Votre code, vérification et interprétation :

# Q04. Ajouter le test t apparié avec group=id ; vérifier avec t.test(paired=TRUE) sur les vecteurs alignés.
# Votre code, vérification et interprétation :

# Q05. Comparer le test indépendant sur les mêmes mesures au test apparié. Expliquer pourquoi les deux p-values diffèrent.
# Votre code, vérification et interprétation :

# Q06. Calculer le changement moyen et son IC dans le sens après − avant. Ajouter un tableau descriptif de la différence et son IC.
# Votre code, vérification et interprétation :

# Q07. Pour l'événement binaire, construire les transitions avant/après et appliquer McNemar sur les paires renseignées. Repérer les discordances.
# Votre code, vérification et interprétation :

# Q08. Représenter les transitions avec tbl_cross et comparer le test apparié en format long avec add_p(group=id).
# Votre code, vérification et interprétation :

# Q09. Revenir à l'enquête principale : construire un tableau de sport selon sexe dans chaque niveau d'études avec tbl_strata. Contrôler les N par strate.
# Votre code, vérification et interprétation :

# Q10. Exporter les résultats, puis expliquer la distinction entre stratification, appariement et pondération. Identifier l'unité correcte pour chaque analyse.
# Votre code, vérification et interprétation :
