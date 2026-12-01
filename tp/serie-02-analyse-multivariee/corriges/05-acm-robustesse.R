# Série 02 — Jour 05
# ACM : variables supplémentaires et choix analytiques
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j05_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Une variable supplémentaire est projetée après construction de l'espace : elle n'intervient pas dans la définition des axes. Cela permet d'étudier les caractéristiques sociales des individus sans les intégrer d'emblée à la géométrie des pratiques. Pour comparer deux analyses, distinguer la modification des variables et celle des individus. Les axes peuvent changer de signe, d'ordre ou de direction.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j05"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Définir les cinq pratiques actives et les trois caractéristiques supplémentaires âge, sexe, niveau d’études. Comparer les effectifs complets pour les deux ensembles.
sup <- c("age", "sexe", "nivetud")
ok_act <- complete.cases(d[pratiques]); ok <- complete.cases(d[c(pratiques, sup)])
print(c(total = nrow(d), complets_actifs = sum(ok_act), complets_avec_sup = sum(ok)))

# Q02. Sur les mêmes individus, former le tableau actif et ajouter les trois variables supplémentaires. Vérifier types et ordre des colonnes.
dd <- d[ok, ]; x <- base_acm(dd)
xsup <- cbind(x, age = dd$age, sexe = factor(dd$sexe, ordered = FALSE),
              niveau = factor(dd$nivetud, ordered = FALSE))
xsup <- droplevels(xsup)
print(names(xsup)); str(xsup)
stopifnot(is.numeric(xsup$age), is.factor(xsup$sexe), is.factor(xsup$niveau))

# Q03. Estimer deux ACM, avec et sans variables supplémentaires, sur le même échantillon. Comparer les valeurs propres.
a <- FactoMineR::MCA(x, graph = FALSE, ncp = 3)
b <- FactoMineR::MCA(xsup, quanti.sup = 6, quali.sup = 7:8, graph = FALSE, ncp = 3)
print(cbind(a$eig[, 1], b$eig[, 1]))
stopifnot(max(abs(a$eig[, 1]-b$eig[, 1])) < 1e-6)

# Q04. Comparer les coordonnées individuelles en tenant compte du signe et de l’éventuel échange des axes. Interpréter la matrice.
print(round(abs(cor(a$ind$coord, b$ind$coord)), 4))
# Les deux espaces actifs doivent être équivalents ; des valeurs propres égales permettent une rotation.

# Q05. Extraire les corrélations de l’âge supplémentaire avec les axes. Pourquoi ne figure-t-il pas parmi les contributions actives ?
print(b$quanti.sup$coord)
# L'âge est projeté comme corrélation avec les scores après estimation, il ne définit pas les axes.

# Q06. Extraire les coordonnées des modalités supplémentaires de sexe et niveau d’études. Exporter leur carte.
print(b$quali.sup$coord)
sauver_png(file.path(out, "supplementaires.png"), carte(b$quali.sup$coord, titre = "Caractéristiques supplémentaires"))
# Interpréter les positions relativement aux axes déjà définis par les pratiques.

# Q07. Calculer, par groupe de sexe, l’effectif et la moyenne du score sur l’axe 1. Comparer les résultats aux positions supplémentaires sans supposer la même échelle.
print(table(xsup$sexe)); print(tapply(b$ind$coord[, 1], xsup$sexe, mean))
# Le barycentre des scores et les coordonnées supplémentaires d'ACM n'utilisent pas nécessairement la même normalisation.

# Q08. Refaire l’ACM sans la variable cuisine, mais sans changer les individus. Comparer les valeurs propres et les corrélations absolues entre axes.
reduit <- x[, setdiff(names(x), "cuisine"), drop = FALSE]
c <- FactoMineR::MCA(reduit, graph = FALSE, ncp = 3)
print(c$eig); print(round(abs(cor(a$ind$coord, c$ind$coord)), 3))
# Corrélations proches de 1 : scores similaires sur les axes correspondants ; pas identité de tous les résultats.

# Q09. Repérer les individus pour lesquels la position relative sur le premier axe change le plus, après alignement du signe. Si l’axe 1 ne correspond plus, le signaler.
cors <- cor(a$ind$coord[, 1], c$ind$coord)
k <- which.max(abs(cors)); signe <- ifelse(cors[k] < 0, -1, 1)
ecart <- abs(as.numeric(scale(a$ind$coord[, 1]))-signe*as.numeric(scale(c$ind$coord[, k])))
print(c(axe_correspondant = k, correlation = cors[k]))
print(head(dd$id[order(ecart, decreasing = TRUE)]))
# Comparaison des scores standardisés, conditionnelle à une correspondance raisonnable des axes.

# Q10. Comparer l’ACM des cas complets actifs à celle des cas complets avec supplémentaires. Quelle décision fait changer la population ?
aa <- FactoMineR::MCA(base_acm(d[ok_act, ]), graph = FALSE, ncp = 3)
print(rbind(actifs = head(aa$eig[, 2], 2), avec_sup = head(a$eig[, 2], 2)))
# Les variables supplémentaires n'ont pas changé la géométrie à échantillon fixé.
# Ici, la restriction à des cas complets sur plus de variables peut changer les résultats.

# Q11. Tester une stratégie alternative : conserver les valeurs manquantes des variables actives comme modalité explicite. Quantifier les NA avant de l’appliquer. Pourquoi n’est-ce pas de l’imputation ?
y <- base_acm(d)
print(colSums(is.na(y)))
for (v in names(y)) {
  z <- as.character(y[[v]]); z[is.na(z)] <- paste0(v, ":manquant")
  y[[v]] <- factor(z)
}
alt <- FactoMineR::MCA(y, graph = FALSE, ncp = 3)
print(alt$eig[1:2, ])
# Une modalité manquant peut structurer un axe. Aucune valeur réelle n'est reconstituée.
# Si aucun NA n'existe, cette alternative ne change pas la population active.

# Q12. Produire un tableau des variantes et une recommandation motivée. Distinguer variables actives, supplémentaires et traitement des manquants.
variantes <- data.frame(modele = c("actifs seuls", "avec sup", "sans cuisine", "cas actifs complets", "NA explicites"),
 n = c(nrow(x), nrow(xsup), nrow(reduit), sum(ok_act), nrow(y)),
 J = c(ncol(x), ncol(x), ncol(reduit), length(pratiques), ncol(y)),
 plan_pct = c(sum(a$eig[1:2, 2]), sum(b$eig[1:2, 2]), sum(c$eig[1:2, 2]),
             sum(aa$eig[1:2, 2]), sum(alt$eig[1:2, 2])))
print(variantes); write.csv(variantes, file.path(out, "variantes.csv"), row.names = FALSE)
# Retenir une analyse dont les variables correspondent à la question sur les pratiques.
# Présenter les variantes comme contrôles de sensibilité, pas sélectionner le plus grand % d'inertie.
