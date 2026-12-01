# SERIE 01 BIS — JOUR 10 — Dossier appliqué : pratiques sportives et différenciations sociales
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 5 h. À rendre : dossier reproductible, tableaux prêts à publier et note de 500–700 mots.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j10"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Charger le vrai jeu de données hdv2003 de questionr, dans un environnement local. Documenter la source, le millésime et l'unité d'observation.
# Votre code, vérification et interprétation :

# Q02. Formuler une question descriptive : comment la pratique sportive varie-t-elle selon sexe, âge et niveau d'études ? Créer une variable binaire explicite et des classes d'âge justifiées.
# Votre code, vérification et interprétation :

# Q03. Établir le bilan des manquants, distinguer la population de chaque tableau et ne pas utiliser les poids pédagogiques comme des poids d'enquête validés.
# Votre code, vérification et interprétation :

# Q04. Produire le tableau 1 des caractéristiques selon pratique sportive, avec total, n valides, libellés, statistiques et dénominateurs adaptés.
# Votre code, vérification et interprétation :

# Q05. Ajouter les tests de comparaison adaptés, définir la famille de tests et corriger Holm. Vérifier les p-values sur des données non arrondies.
# Votre code, vérification et interprétation :

# Q06. Produire le tableau 2 : proportions de pratique selon niveau d'études avec % en ligne, test global, effectifs attendus et V de Cramér.
# Votre code, vérification et interprétation :

# Q07. Produire le tableau 3 : sport par sexe et classe d'âge. Calculer l'écart de proportions global femmes-hommes dans le sens documenté.
# Votre code, vérification et interprétation :

# Q08. Construire un tableau distinct de différences et IC pour deux groupes de sexe. Vérifier l'événement et la première référence ; contrôler la différence directement.
# Votre code, vérification et interprétation :

# Q09. Mettre en forme les quatre tableaux, exporter en HTML et Word, et produire un fichier numérique des effectifs par sexe et âge. Comparer une cellule à la source.
# Votre code, vérification et interprétation :

# Q10. Rédiger la note de 500–700 mots : question, données, résultats chiffrés, IC et tests, stratification, limites. Recréer le dossier depuis une session R neuve.
# Votre code, vérification et interprétation :
