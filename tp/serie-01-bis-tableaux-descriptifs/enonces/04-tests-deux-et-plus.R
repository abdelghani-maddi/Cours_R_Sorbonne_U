# SERIE 01 BIS — JOUR 04 — Choisir un test de comparaison : deux groupes ou plus
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableau à tests explicites, diagnostic des distributions et comparaisons post-hoc.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j04"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Préparer un tableau de description selon sexe, sans test. Décrire les effectifs disponibles, la distribution et l'asymétrie des heures et des dépenses.
# Votre code, vérification et interprétation :

# Q02. Construire un tableau à deux groupes et examiner les tests automatiques de add_p(). Pourquoi préférer les choisir explicitement ?
# Votre code, vérification et interprétation :

# Q03. Forcer Welch pour heures, Wilcoxon pour dépenses, khi-deux sans correction pour sport et niveau. Afficher les notes et les p-values non arrondies.
# Votre code, vérification et interprétation :

# Q04. Comparer les p-values avec t.test(), wilcox.test() et chisq.test() directement. Vérifier deux concordances numériques.
# Votre code, vérification et interprétation :

# Q05. Comparer Welch à Student avec var.equal=TRUE. Vérifier les variances, mais ne pas choisir a posteriori le test donnant le plus petit p.
# Votre code, vérification et interprétation :

# Q06. Comparer les heures entre trois niveaux d'études. Estimer ANOVA classique, ANOVA de Welch et Kruskal-Wallis, en distinguant leurs hypothèses.
# Votre code, vérification et interprétation :

# Q07. Construire un tableau multigroupe avec add_p(test=...). Pourquoi un p global ne dit-il pas quelles paires diffèrent ?
# Votre code, vérification et interprétation :

# Q08. Effectuer des comparaisons post-hoc par paires : t-tests de Welch et Wilcoxon avec Holm. Identifier les trois paires et la famille corrigée.
# Votre code, vérification et interprétation :

# Q09. Calculer les écarts de moyennes par paire et leurs IC95 % non simultanés. Ne pas les confondre avec des IC ajustés pour multiplicité.
# Votre code, vérification et interprétation :

# Q10. Exporter les tableaux et les contrastes. Rédiger une interprétation qui sépare choix du test, résultat global, comparaison par paire et ampleur.
# Votre code, vérification et interprétation :
