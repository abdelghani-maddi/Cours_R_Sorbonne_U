# SERIE 01 BIS — JOUR 02 — Dénominateurs, données manquantes et réponses multiples
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : audit, tableau des réponses multiples et tableau Likert.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j02"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Comparer non-réponse à une variable et non-réponse à une question à choix multiples. Vérifier la cohérence des trois indicateurs motifs.
# Votre code, vérification et interprétation :

# Q02. Calculer la part des réponses valides à sport par sexe et âge. Repérer des dénominateurs différents.
# Votre code, vérification et interprétation :

# Q03. Présenter les non-réponses comme ligne d'information avec missing_stat. Puis recoder NA en catégorie explicite et comparer les pourcentages.
# Votre code, vérification et interprétation :

# Q04. Produire la proportion de chaque motif parmi les personnes ayant répondu, sans faire sommer les trois pourcentages à 100 %.
# Votre code, vérification et interprétation :

# Q05. Calculer la part de chaque motif parmi les citations (mentions) et comparer à la part parmi les personnes.
# Votre code, vérification et interprétation :

# Q06. Passer les motifs en format long avec id. Vérifier le nombre de personnes et le nombre de lignes, puis reconstruire les dénominateurs.
# Votre code, vérification et interprétation :

# Q07. Calculer le nombre de motifs cités par personne (0–3). Préserver NA pour les non-répondants. Comparer à un rowSums naïf.
# Votre code, vérification et interprétation :

# Q08. Construire tbl_likert() avec deux questions ordinales de mêmes modalités. Afficher les N disponibles et vérifier l'ordre.
# Votre code, vérification et interprétation :

# Q09. Créer un indicateur satisfait (deux modalités favorables), calculer la proportion et l'IC binomial de Wilson. Dire ce que le regroupement masque.
# Votre code, vérification et interprétation :

# Q10. Exporter les tableaux et une table numérique des mentions. Rédiger une note sur non-réponse, choix multiples et échelle ordinale.
# Votre code, vérification et interprétation :
