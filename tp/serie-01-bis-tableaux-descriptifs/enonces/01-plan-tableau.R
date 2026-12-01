# SERIE 01 BIS — JOUR 01 — Construire un tableau à partir d'une question sociologique
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 3 h 30. À rendre : fiche de spécification, diagnostic et trois versions du tableau.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j01"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Identifier l'unité, le domaine, la variable de comparaison et les variables à décrire. Vérifier la clé et les niveaux.
# Votre code, vérification et interprétation :

# Q02. Créer un dictionnaire avec type statistique, unité, événement, dénominateur et choix de résumé. Distinguer stockage R et sens statistique.
# Votre code, vérification et interprétation :

# Q03. Établir les distributions et les manquants par sexe avant de choisir moyenne ou médiane. Contrôler les asymétries.
# Votre code, vérification et interprétation :

# Q04. Construire le tableau par défaut, inspecter table_body et show_header_names(). Repérer une décision automatique qui mérite d'être imposée explicitement.
# Votre code, vérification et interprétation :

# Q05. Construire un tableau avec type, value, statistic, digits, label et include explicitement définis. Faire apparaître n/N plutôt que seulement n.
# Votre code, vérification et interprétation :

# Q06. Comparer continuous et continuous2 pour heures et dépenses. Afficher n disponible, moyenne/ET, médiane/quartiles et étendue avec des unités.
# Votre code, vérification et interprétation :

# Q07. Construire un tableau de statistiques en colonnes avec tbl_wide_summary : moyenne, ET, médiane, P10, P90. Vérifier un percentile avec quantile(type=2).
# Votre code, vérification et interprétation :

# Q08. Comparer n de l'en-tête, add_n() et dénominateurs par groupe pour sport. Calculer manuellement deux cellules.
# Votre code, vérification et interprétation :

# Q09. Extraire une statistique pour le texte avec inline_text() et contrôler la moyenne globale pondérée par les effectifs valides des groupes.
# Votre code, vérification et interprétation :

# Q10. Exporter les trois représentations, conserver les objets RDS et rédiger trois phrases interprétables sans regarder le script.
# Votre code, vérification et interprétation :
