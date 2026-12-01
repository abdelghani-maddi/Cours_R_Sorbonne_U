# SERIE 01 BIS — JOUR 03 — Tableaux croisés : structure, association et diagnostics
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tables croisées avec marges, profils, résidus et un diagnostic de confusion.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j03"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau 3×2 niveau × sport sur cas complets. Vérifier effectifs, marges et nombre d'exclusions.
# Votre code, vérification et interprétation :

# Q02. Produire tbl_cross() en effectifs, puis en pourcentages ligne, colonne et cellule. Associer chaque version à une question différente.
# Votre code, vérification et interprétation :

# Q03. Calculer les trois pourcentages directement ; contrôler que les sommes sont égales à 100 au bon endroit.
# Votre code, vérification et interprétation :

# Q04. Choisir la marge utile et supprimer les marges si nécessaire. Construire le tableau transposé pour répondre à la question inverse.
# Votre code, vérification et interprétation :

# Q05. Ajouter un test global d'indépendance du khi-deux. Vérifier les effectifs attendus, la statistique, les ddl et la valeur-p avec R.
# Votre code, vérification et interprétation :

# Q06. Calculer les résidus de Pearson et les résidus standardisés. Repérer les cellules qui s'écartent de l'indépendance.
# Votre code, vérification et interprétation :

# Q07. Calculer le V de Cramér, ajouter cette mesure au diagnostic et expliquer pourquoi un petit p ne donne pas une taille d'association.
# Votre code, vérification et interprétation :

# Q08. Créer un petit tableau rare fictif et comparer Fisher et khi-deux. Examiner les attendus avant de choisir.
# Votre code, vérification et interprétation :

# Q09. Étudier l'association niveau × sport séparément par classe d'âge avec tbl_strata. Contrôler les différences de composition.
# Votre code, vérification et interprétation :

# Q10. Exporter les quatre versions, le test global et les profils/résidus numériques. Rédiger une conclusion avec dénominateur, ampleur et prudence.
# Votre code, vérification et interprétation :
