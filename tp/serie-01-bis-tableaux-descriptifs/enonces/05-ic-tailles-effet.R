# SERIE 01 BIS — JOUR 05 — Incertitude, différences, tailles d'effet et multiplicité
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableaux d'IC, différences brutes et ajustement de multiplicité.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j05"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau global pour heures, sport et culture. Ajouter un IC de moyenne (t) et des IC de proportions (Wilson).
# Votre code, vérification et interprétation :

# Q02. Vérifier l'IC de la moyenne des heures à la main. Comparer à t.test() et à la moyenne ± écart-type.
# Votre code, vérification et interprétation :

# Q03. Vérifier l'IC de Wilson de sport (sans correction de continuité). Expliquer pourquoi l'IC de Wald naïf est fragile près de 0 ou 1.
# Votre code, vérification et interprétation :

# Q04. Construire un tableau de différences entre femmes et hommes avec add_difference : Welch pour heures, différence de proportions pour sport/culture. Afficher le sens de soustraction.
# Votre code, vérification et interprétation :

# Q05. Retrouver les écarts avec des calculs directs. Vérifier le sens de l'estimation dans table_body, sans lire les chaînes arrondies.
# Votre code, vérification et interprétation :

# Q06. Calculer la différence moyenne standardisée (SMD) des heures avec une variance de référence explicitée. Comparer à add_difference(test='smd').
# Votre code, vérification et interprétation :

# Q07. Calculer différence de proportions, ratio de proportions et rapport de cotes pour le sport. Comparer les échelles sans les assimiler.
# Votre code, vérification et interprétation :

# Q08. Définir une famille de cinq tests sur des indicateurs de loisirs. Ajouter les corrections Holm et BH dans deux tableaux distincts.
# Votre code, vérification et interprétation :

# Q09. Vérifier les p ajustées à la main et expliquer pourquoi l'ajustement n'est pas appliqué seulement aux p < 0,05.
# Votre code, vérification et interprétation :

# Q10. Exporter un tableau d'estimations et un tableau de tests corrigés. Rédiger deux conclusions où l'importance substantielle ne se réduit pas au seuil de 5 %.
# Votre code, vérification et interprétation :
