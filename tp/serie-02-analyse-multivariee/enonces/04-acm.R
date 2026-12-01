# Série 02 — Jour 04
# ACM : construire un espace de pratiques culturelles et de loisirs
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j04_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# L'ACM traite simultanément plusieurs variables qualitatives actives. Elle repose sur le tableau disjonctif complet : une colonne par modalité, une seule valeur 1 par variable et par individu. L'espace est défini par les variables actives et leurs modalités. Les modalités qui coexistent souvent peuvent être proches, mais il faut contrôler les contributions, les cos² et les fréquences. Deux modalités de la même variable sont exclusives. Les pourcentages d'inertie bruts de l'ACM sont souvent modestes : ils ne se lisent pas comme ceux de l'ACP.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j04"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Examiner les cinq variables actives de loisirs (sport, cinéma, BD, bricolage, cuisine). Vérifier modalités et données manquantes.
# Votre code et votre interprétation :

# Q02. Préparer les cas complets sur ces cinq variables seulement ; conserver les identifiants. Expliquer la conséquence d’une exclusion.
# Votre code et votre interprétation :

# Q03. Construire manuellement le tableau disjonctif complet. Vérifier les sommes lignes et colonnes. Pourquoi cinq 1 par ligne ?
# Votre code et votre interprétation :

# Q04. Estimer l’ACM avec FactoMineR::MCA et conserver 5 axes si disponibles. Inspecter la structure du résultat.
# Votre code et votre interprétation :

# Q05. Vérifier l’inertie totale théorique (K/J − 1) où K est le nombre de modalités et J le nombre de variables. Calculer la part du plan.
# Votre code et votre interprétation :

# Q06. Calculer la fréquence des modalités et identifier les moins fréquentes. Ne pas confondre fréquence et contribution.
# Votre code et votre interprétation :

# Q07. Construire un tableau des coordonnées, contributions et cos² des modalités pour les axes 1 et 2. Vérifier que les contributions somment à 100 % sur chaque axe.
# Votre code et votre interprétation :

# Q08. Identifier les trois premières contributions de chaque axe. Comparer aux contributions moyennes (100/K) sans en faire un test.
# Votre code et votre interprétation :

# Q09. Tracer la carte des modalités et proposer une dénomination provisoire pour chaque axe. Contrôler les cos² avant de conclure.
# Votre code et votre interprétation :

# Q10. Tracer le nuage des individus sans afficher 2 000 noms. Repérer les individus extrêmes sur l’axe 1 et vérifier leurs réponses.
# Votre code et votre interprétation :

# Q11. Choisir deux pratiques différentes et vérifier leur cooccurrence dans un tableau croisé. La proximité des modalités suffit-elle pour déduire une relation directe ?
# Votre code et votre interprétation :

# Q12. Exporter le tableau des modalités et les coordonnées des individus avec leur id. Rédiger une synthèse prudente du plan.
# Votre code et votre interprétation :
