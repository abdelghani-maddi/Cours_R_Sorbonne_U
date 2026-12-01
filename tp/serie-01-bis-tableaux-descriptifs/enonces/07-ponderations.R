# SERIE 01 BIS — JOUR 07 — Enquêtes pondérées et plans de sondage
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : comparaison non pondérée/pondérée, estimation et IC de sondage.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j07"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Documenter le plan fictif : strates, grappes et poids. Vérifier le nombre de grappes par strate, les poids positifs et leur somme.
# Votre code, vérification et interprétation :

# Q02. Calculer la proportion de sportifs non pondérée, puis la proportion pondérée parmi les réponses valides. Écrire la formule.
# Votre code, vérification et interprétation :

# Q03. Créer un objet de sondage avec survey::svydesign, ids, strata et weights. Vérifier la concordance de svymean() avec le calcul précédent.
# Votre code, vérification et interprétation :

# Q04. Comparer à un plan qui utilise les mêmes poids mais ignore les grappes et strates. Distinguer estimation ponctuelle et erreur standard.
# Votre code, vérification et interprétation :

# Q05. Construire tbl_svysummary() avec les pourcentages pondérés et les effectifs observés. Afficher les N non pondérés dans les en-têtes.
# Votre code, vérification et interprétation :

# Q06. Comparer aux statistiques non pondérées en colonnes adjacentes avec tbl_merge(). Documenter la nature des effectifs.
# Votre code, vérification et interprétation :

# Q07. Ajouter des tests de sondage : t-test adapté au plan et khi-deux ajusté de Rao-Scott. Vérifier le test pour le sport.
# Votre code, vérification et interprétation :

# Q08. Construire un tableau global pondéré avec intervalles de confiance. Retrouver la moyenne des heures par svymean().
# Votre code, vérification et interprétation :

# Q09. Estimer le sport dans le domaine des 18–39 ans avec subset() sur l'objet de sondage, plutôt que reconstruire naïvement le plan.
# Votre code, vérification et interprétation :

# Q10. Exporter les tableaux et les estimations. Rédiger une notice sur la signification des poids, les manquants et le plan de sondage.
# Votre code, vérification et interprétation :
