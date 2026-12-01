# SERIE 01 BIS — JOUR 08 — Statistiques personnalisées et architecture de tableaux
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : indicateurs sur mesure, tableaux combinés et réutilisables.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j08"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau tbl_continuous des dépenses selon le niveau et la situation, en colonnes selon sexe. Lire la structure lignes/colonnes.
# Votre code, vérification et interprétation :

# Q02. Retrouver la médiane des dépenses dans une cellule à l'aide de filter() et median(). Contrôler les n disponibles.
# Votre code, vérification et interprétation :

# Q03. Ajouter une statistique personnalisée de dispersion robuste aux tableaux de mesures : l'écart interquartile. Comparer à IQR(type=2).
# Votre code, vérification et interprétation :

# Q04. Écrire une fonction retournant le pourcentage au-dessus d'un seuil de 50 €/mois, sur cas valides, avec tbl_custom_summary. Indiquer que le seuil est pédagogique.
# Votre code, vérification et interprétation :

# Q05. Comparer deux fonctions de résumé sur les mêmes variables en juxtaposant moyenne/ET et médiane/quartiles avec tbl_merge().
# Votre code, vérification et interprétation :

# Q06. Empiler deux blocs thématiques avec tbl_stack(). Définir les titres de sections et conserver des statistiques cohérentes.
# Votre code, vérification et interprétation :

# Q07. Construire une table par zone, avec tbl_strata(), puis ajouter un titre de strate qui indique son N. Contrôler les effectifs.
# Votre code, vérification et interprétation :

# Q08. Construire une fonction réutilisable qui accepte une variable de comparaison avec {{ by }}. Tester sur sexe et zone.
# Votre code, vérification et interprétation :

# Q09. Extraire les objets de présentation et construire séparément un fichier numérique par groupe. Montrer pourquoi as_tibble() ne suffit pas pour une méta-analyse.
# Votre code, vérification et interprétation :

# Q10. Exporter les tableaux et le fichier numérique. Rédiger un guide court de choix entre tbl_summary, tbl_continuous, tbl_custom_summary, merge, stack et strata.
# Votre code, vérification et interprétation :
