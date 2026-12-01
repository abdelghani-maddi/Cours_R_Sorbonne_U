# Série 02 — Jour 03
# AFC : analyser les profils d’un tableau croisé
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j03_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# L'AFC porte sur un tableau de contingence : elle compare des profils lignes et colonnes en tenant compte des masses marginales (distance du khi-deux). L'inertie totale vaut χ² / N. Le plan résume l'association, pas les effectifs bruts. Les proximités entre lignes (ou entre colonnes) sont interprétables dans leur propre nuage ; une distance ligne-colonne n'a pas la même signification. Revenir aux cellules et aux résidus.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j03"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Construire le tableau niveau d’études × occupation actuelle. Compter les personnes exclues pour manque de données et supprimer les marges nulles.
# Votre code et votre interprétation :

# Q02. Afficher masses lignes et colonnes. Calculer les profils lignes et vérifier que chaque ligne totalise 100 %.
# Votre code et votre interprétation :

# Q03. Calculer les profils colonnes. Expliquer la différence entre « occupation sachant diplôme » et « diplôme sachant occupation ».
# Votre code et votre interprétation :

# Q04. Calculer le χ², les effectifs attendus et les résidus de Pearson. Repérer les cellules faiblement attendues. Pourquoi ne pas surinterpréter la valeur-p ?
# Votre code et votre interprétation :

# Q05. Estimer l’AFC avec FactoMineR::CA. Vérifier que la somme des valeurs propres correspond à χ²/N.
# Votre code et votre interprétation :

# Q06. Calculer la part d’inertie du plan 1-2 et expliquer ce qu’elle mesure. Quel est le nombre maximal d’axes ?
# Votre code et votre interprétation :

# Q07. Identifier les trois modalités lignes qui contribuent le plus à l’axe 1, avec leurs coordonnées et leurs cos².
# Votre code et votre interprétation :

# Q08. Faire le même diagnostic pour les colonnes sur l’axe 2. Interpréter le signe relatif des coordonnées, pas leur valeur absolue isolée.
# Votre code et votre interprétation :

# Q09. Exporter deux cartes séparées (lignes et colonnes). Repérer deux profils lignes proches et contrôler leur proximité dans le tableau de profils.
# Votre code et votre interprétation :

# Q10. Identifier la cellule de résidu positif le plus élevé, puis celle de résidu négatif le plus bas. Vérifier observé et attendu.
# Votre code et votre interprétation :

# Q11. Comparer le classement des modalités lignes selon contributions et cos² du plan. Pourquoi une modalité rare éloignée peut-elle mériter prudence ?
# Votre code et votre interprétation :

# Q12. Exporter les profils et le diagnostic. Rédiger un commentaire de 5 lignes associant axes, profils, résidus et limites.
# Votre code et votre interprétation :
