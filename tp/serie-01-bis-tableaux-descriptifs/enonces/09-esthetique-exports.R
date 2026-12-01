# SERIE 01 BIS — JOUR 09 — Esthétique, lisibilité, accessibilité et exports
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableau de publication HTML et Word, fichier Excel de résultats numériques.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j09"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau mixte avec des tests choisis pour chaque variable. Appliquer le thème français avant construction, puis le réinitialiser.
# Votre code, vérification et interprétation :

# Q02. Inspecter show_header_names() avant personnalisation. Définir les en-têtes, la colonne globale et un en-tête englobant uniquement les groupes.
# Votre code, vérification et interprétation :

# Q03. Ajouter titre et notes de lecture : unités, n/N, méthodes et non-réponse. Ne pas supprimer les notes de test.
# Votre code, vérification et interprétation :

# Q04. Hiérarchiser les libellés, les modalités et les résultats. Utiliser bold_labels, italicize_levels et bold_p ; expliquer la limite du gras.
# Votre code, vérification et interprétation :

# Q05. Masquer temporairement la colonne des p-values, puis la réafficher. Contrôler que les valeurs numériques n'ont pas changé.
# Votre code, vérification et interprétation :

# Q06. Convertir en gt et construire une charte sobre : police, taille, alignement, séparateurs, lignes alternées discrètes. Conserver les notes.
# Votre code, vérification et interprétation :

# Q07. Exporter le tableau HTML et contrôler le fichier. Expliquer pourquoi l'export garde la présentation alors qu'un CSV ne la garde pas.
# Votre code, vérification et interprétation :

# Q08. Exporter un tableau modifiable dans Word avec as_flex_table et flextable. Vérifier que le document est créé, et contrôler le rendu dans Word.
# Votre code, vérification et interprétation :

# Q09. Produire un classeur Excel avec résultats numériques, données de contrôle et version de lecture. Distinguer les cellules de calcul des chaînes formatées.
# Votre code, vérification et interprétation :

# Q10. Rédiger une checklist de relecture et exporter l'objet gtsummary. Mentionner ce qui doit être vérifié manuellement dans le navigateur, Word et Excel.
# Votre code, vérification et interprétation :
