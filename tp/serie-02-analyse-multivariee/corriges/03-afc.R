# Série 02 — Jour 03
# AFC : analyser les profils d’un tableau croisé
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j03_nom.R.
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
sel <- complete.cases(d[, c("nivetud", "occup")])
x <- droplevels(d[sel, c("nivetud", "occup")])
tab <- table(x$nivetud, x$occup)
print(tab); print(c(retenus = sum(tab), exclus = sum(!sel)))
stopifnot(all(rowSums(tab)>0), all(colSums(tab)>0), sum(tab)==sum(sel))

# Q02. Afficher masses lignes et colonnes. Calculer les profils lignes et vérifier que chaque ligne totalise 100 %.
print(prop.table(rowSums(tab))); print(prop.table(colSums(tab)))
prof <- prop.table(tab, 1); print(round(100*prof, 1))
stopifnot(max(abs(rowSums(prof)-1)) < 1e-10)

# Q03. Calculer les profils colonnes. Expliquer la différence entre « occupation sachant diplôme » et « diplôme sachant occupation ».
print(round(100*prop.table(tab, 2), 1))
# Le premier conditionne sur le niveau d'études (dénominateur ligne) ;
# le second sur l'occupation (dénominateur colonne).

# Q04. Calculer le χ², les effectifs attendus et les résidus de Pearson. Repérer les cellules faiblement attendues. Pourquoi ne pas surinterpréter la valeur-p ?
test <- chisq.test(tab, correct = FALSE)
print(test); print(round(test$expected, 1)); print(sum(test$expected<5))
print(round(test$residuals, 2))
# Si les effectifs attendus sont faibles, l'approximation asymptotique est fragile.
# L'extrait pédagogique et son plan ne permettent pas une inférence nationale.

# Q05. Estimer l’AFC avec FactoMineR::CA. Vérifier que la somme des valeurs propres correspond à χ²/N.
afc <- FactoMineR::CA(as.matrix(tab), ncp = 2, graph = FALSE)
print(afc$eig)
stopifnot(abs(sum(afc$eig[, 1])-unname(test$statistic)/sum(tab)) < 1e-8)

# Q06. Calculer la part d’inertie du plan 1-2 et expliquer ce qu’elle mesure. Quel est le nombre maximal d’axes ?
print(sum(afc$eig[1:2, 2])); print(min(nrow(tab)-1, ncol(tab)-1))
# Part de l'écart à l'indépendance résumée par les deux axes, pas % de personnes expliquées.

# Q07. Identifier les trois modalités lignes qui contribuent le plus à l’axe 1, avec leurs coordonnées et leurs cos².
l <- data.frame(coord = afc$row$coord[, 1], ctr = afc$row$contrib[, 1], cos2 = afc$row$cos2[, 1])
print(head(l[order(l$ctr, decreasing = TRUE), ], 3))
stopifnot(abs(sum(l$ctr)-100) < 1e-6)

# Q08. Faire le même diagnostic pour les colonnes sur l’axe 2. Interpréter le signe relatif des coordonnées, pas leur valeur absolue isolée.
c2 <- data.frame(coord = afc$col$coord[, 2], ctr = afc$col$contrib[, 2], cos2 = afc$col$cos2[, 2])
print(head(c2[order(c2$ctr, decreasing = TRUE), ], 3))
# Les signes peuvent être inversés ensemble sans changer la structure de l'AFC.

# Q09. Exporter deux cartes séparées (lignes et colonnes). Repérer deux profils lignes proches et contrôler leur proximité dans le tableau de profils.
sauver_png(file.path(out, "lignes.png"), carte(afc$row$coord, titre = "Niveaux d'études"))
sauver_png(file.path(out, "colonnes.png"), carte(afc$col$coord, titre = "Occupations"))
dist_plan <- as.matrix(dist(afc$row$coord[, 1:2])); diag(dist_plan) <- Inf
ij <- which(dist_plan == min(dist_plan), arr.ind = TRUE)[1, ]
print(round(prof[ij, , drop = FALSE], 3))
# Une proximité projetée n'est pas une preuve d'identité des profils complets.

# Q10. Identifier la cellule de résidu positif le plus élevé, puis celle de résidu négatif le plus bas. Vérifier observé et attendu.
ij_plus <- arrayInd(which.max(test$residuals), dim(tab))
ij_moins <- arrayInd(which.min(test$residuals), dim(tab))
for (ij in list(ij_plus, ij_moins)) {
  cat(rownames(tab)[ij[1]], colnames(tab)[ij[2]], "\n")
  print(c(observe = tab[ij[1], ij[2]], attendu = test$expected[ij[1], ij[2]], residu = test$residuals[ij[1], ij[2]]))
}

# Q11. Comparer le classement des modalités lignes selon contributions et cos² du plan. Pourquoi une modalité rare éloignée peut-elle mériter prudence ?
diagnostic <- data.frame(masse = prop.table(rowSums(tab)), ctr1 = afc$row$contrib[, 1],
                         cos2_plan = rowSums(afc$row$cos2[, 1:2]))
print(diagnostic[order(diagnostic$ctr1, decreasing = TRUE), ])
# La contribution dépend de la masse ET de la coordonnée au carré ; la rareté rend un profil instable.

# Q12. Exporter les profils et le diagnostic. Rédiger un commentaire de 5 lignes associant axes, profils, résidus et limites.
write.csv(prof, file.path(out, "profils_lignes.csv"))
write.csv(diagnostic, file.path(out, "diagnostic_lignes.csv"))
cat("Inertie du plan :", round(sum(afc$eig[1:2, 2]), 1), "%\n")
print(head(l[order(l$ctr, decreasing = TRUE), ], 3))
# Nommer l'opposition des modalités contributrices après examen de leurs profils.
# Les résidus désignent les cellules qui s'écartent de l'indépendance.
# Les deux cartes résument des profils, et les modalités rares sont à vérifier.
# Association descriptive, sans causalité ni généralisation nationale.
