# Série 02 — Jour 04
# ACM : construire un espace de pratiques culturelles et de loisirs
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j04_nom.R.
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
print(pratiques)
for (v in pratiques) { cat(v, "\n"); print(table(d[[v]], useNA = "ifany")) }
print(colSums(is.na(d[pratiques])))

# Q02. Préparer les cas complets sur ces cinq variables seulement ; conserver les identifiants. Expliquer la conséquence d’une exclusion.
ok <- complete.cases(d[pratiques]); x <- base_acm(d[ok, ])
ids <- d$id[ok]
print(c(retenus = nrow(x), exclus = sum(!ok)))
stopifnot(!anyNA(x), nrow(x)==length(ids), !anyDuplicated(ids))
# La population analysée peut changer avec les variables actives.

# Q03. Construire manuellement le tableau disjonctif complet. Vérifier les sommes lignes et colonnes. Pourquoi cinq 1 par ligne ?
blocs <- lapply(x, function(v) sapply(levels(v), function(m) as.integer(v == m)))
Z <- do.call(cbind, blocs)
print(head(Z)); print(dim(Z)); print(colSums(Z))
stopifnot(all(rowSums(Z)==length(pratiques)), ncol(Z)==sum(sapply(x,nlevels)))

# Q04. Estimer l’ACM avec FactoMineR::MCA et conserver 5 axes si disponibles. Inspecter la structure du résultat.
acm <- FactoMineR::MCA(x, ncp = 5, graph = FALSE)
print(names(acm)); print(names(acm$var)); print(names(acm$ind)); print(acm$eig)

# Q05. Vérifier l’inertie totale théorique (K/J − 1) où K est le nombre de modalités et J le nombre de variables. Calculer la part du plan.
J <- ncol(x); K <- ncol(Z)
print(c(theorie = K/J-1, observee = sum(acm$eig[, 1]), plan = sum(acm$eig[1:2, 2])))
stopifnot(abs(sum(acm$eig[, 1])-(K/J-1)) < 1e-6)
# Pourcentages bruts : le codage disjonctif introduit une inertie structurelle.

# Q06. Calculer la fréquence des modalités et identifier les moins fréquentes. Ne pas confondre fréquence et contribution.
freq <- colMeans(Z); print(sort(freq))
# Une modalité peu fréquente peut avoir une coordonnée extrême ; sa contribution dépend aussi de sa masse.

# Q07. Construire un tableau des coordonnées, contributions et cos² des modalités pour les axes 1 et 2. Vérifier que les contributions somment à 100 % sur chaque axe.
m <- data.frame(axe1 = acm$var$coord[, 1], axe2 = acm$var$coord[, 2],
                ctr1 = acm$var$contrib[, 1], ctr2 = acm$var$contrib[, 2],
                cos2_plan = rowSums(acm$var$cos2[, 1:2]))
print(m[order(m$ctr1, decreasing = TRUE), ])
stopifnot(max(abs(colSums(acm$var$contrib)-100)) < 1e-6)

# Q08. Identifier les trois premières contributions de chaque axe. Comparer aux contributions moyennes (100/K) sans en faire un test.
print(100/K)
print(head(m[order(m$ctr1, decreasing = TRUE), ], 3))
print(head(m[order(m$ctr2, decreasing = TRUE), ], 3))
# Le seuil 100/K est une référence descriptive, non une significativité statistique.

# Q09. Tracer la carte des modalités et proposer une dénomination provisoire pour chaque axe. Contrôler les cos² avant de conclure.
sauver_png(file.path(out, "modalites.png"), carte(acm$var$coord, titre = "Pratiques : ACM"))
for (k in 1:2) {
  co <- acm$var$coord[, k]; ct <- acm$var$contrib[, k]; ord <- order(ct, decreasing = TRUE)[1:4]
  print(cbind(coord = co[ord], contribution = ct[ord], cos2 = acm$var$cos2[ord, k]))
}
# Nommer les axes à partir des oppositions de pratiques contributrices et bien représentées,
# sans imposer a priori un axe de capital culturel.

# Q10. Tracer le nuage des individus sans afficher 2 000 noms. Repérer les individus extrêmes sur l’axe 1 et vérifier leurs réponses.
scores <- acm$ind$coord
sauver_png(file.path(out, "individus.png"), plot(scores[, 1:2], pch = 16, cex = .5,
  col = rgb(.2, .35, .45, .35), xlab = "Axe 1", ylab = "Axe 2"))
ix <- c(which.min(scores[, 1]), which.max(scores[, 1]))
print(cbind(id = ids[ix], x[ix, ]))
# Avec des réponses identiques, plusieurs personnes peuvent avoir exactement les mêmes scores.

# Q11. Choisir deux pratiques différentes et vérifier leur cooccurrence dans un tableau croisé. La proximité des modalités suffit-elle pour déduire une relation directe ?
print(table(x$sport, x$cinema)); print(round(prop.table(table(x$sport, x$cinema), 1), 2))
# Non. Le plan est une projection de l'ensemble des variables ; vérifier le tableau initial.

# Q12. Exporter le tableau des modalités et les coordonnées des individus avec leur id. Rédiger une synthèse prudente du plan.
write.csv(m, file.path(out, "modalites.csv"))
write.csv(data.frame(id = ids, scores), file.path(out, "individus.csv"), row.names = FALSE)
cat("Part brute des deux axes :", round(sum(acm$eig[1:2, 2]), 1), "%\n")
# Décrire les principales oppositions et les modalités mal représentées.
# L'ACM est exploratoire : elle ne constitue ni une typologie validée ni un modèle causal.
