# Série 02 — Jour 02
# ACP : comprendre une projection
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j02_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# L'ACP résume des variables quantitatives corrélées en axes orthogonaux. La première composante maximise la variance des scores projetés ; la suivante maximise la variance résiduelle sous contrainte d'orthogonalité. Sur des échelles différentes, centrer-réduire évite que l'unité de mesure domine. Les coordonnées des variables (corrélations avec les axes) ne sont pas simplement les coefficients de rotation. Le signe d'un axe est arbitraire.
# Données swiss : 47 unités régionales suisses de 1888, six indicateurs ; on ne déduit rien sur les comportements individuels.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- datasets::swiss
out <- "resultats/serie-02/j02"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Examiner la documentation, les échelles, les valeurs manquantes et l’unité d’observation. Ne pas traiter les régions comme des individus.
help("swiss", package = "datasets")
print(summary(d)); print(sapply(d, sd)); print(colSums(is.na(d)))
stopifnot(nrow(d) == 47L, !anyNA(d))
# Les indicateurs ne portent pas tous sur les mêmes populations de référence.

# Q02. Calculer la matrice des corrélations. Identifier les deux variables les plus fortement corrélées en valeur absolue (hors diagonale).
R <- cor(d); print(round(R, 2))
ind <- which(upper.tri(R), arr.ind = TRUE)
i <- ind[which.max(abs(R[ind])), ]
cat(colnames(R)[i[1]], colnames(R)[i[2]], R[i[1], i[2]], "\n")

# Q03. Centrer-réduire les variables et vérifier moyennes proches de zéro et écarts-types proches de un. Expliquer pourquoi ce choix change la métrique.
z <- scale(d)
print(colMeans(z)); print(apply(z, 2, sd))
stopifnot(max(abs(colMeans(z))) < 1e-10, max(abs(apply(z, 2, sd)-1)) < 1e-10)

# Q04. Estimer l’ACP avec prcomp(scale. = TRUE). Retrouver la variance totale standardisée via les valeurs propres.
acp <- prcomp(d, center = TRUE, scale. = TRUE)
lambda <- acp$sdev^2
print(lambda); print(sum(lambda))
stopifnot(isTRUE(all.equal(sum(lambda), as.numeric(ncol(d)))))

# Q05. Calculer les parts de variance et leur cumul ; exporter un graphique des valeurs propres. Combien d’axes garder si l’on veut au moins 70 % ? Pourquoi ce seuil est-il conventionnel ?
part <- lambda/sum(lambda); cumul <- cumsum(part)
print(data.frame(axe = seq_along(part), part = part, cumul = cumul))
print(which(cumul >= .70)[1])
sauver_png(file.path(out, "eboulis.png"), plot(seq_along(part), 100*part, type = "b",
  xlab = "Axe", ylab = "% de variance", main = "Éboulis des valeurs propres"))
# Le seuil est une aide à la lecture, pas une règle universelle.

# Q06. Reconstituer manuellement les scores du premier axe par multiplication matricielle. Vérifier la concordance avec acp$x.
scores1 <- drop(z %*% acp$rotation[, 1])
stopifnot(max(abs(scores1-acp$x[, 1])) < 1e-10)
print(head(cbind(scores1, acp$x[, 1])))
# Le coefficient de rotation définit la direction de projection.

# Q07. Calculer les corrélations variables-axes et les comparer aux rotations multipliées par les écarts-types des composantes.
coord <- cor(z, acp$x)
print(round(coord[, 1:2], 3))
stopifnot(max(abs(coord-sweep(acp$rotation, 2, acp$sdev, "*"))) < 1e-10)

# Q08. Tracer le cercle des corrélations avec les deux premiers axes. Donner deux oppositions ou rapprochements en s’appuyant sur les coordonnées.
sauver_png(file.path(out, "cercle.png"), {
  plot(0, 0, type = "n", xlim = c(-1.2, 1.2), ylim = c(-1.2, 1.2), asp = 1,
       xlab = sprintf("Axe 1 (%.1f %%)", 100*part[1]), ylab = sprintf("Axe 2 (%.1f %%)", 100*part[2]))
  t <- seq(0, 2*pi, length.out = 300); lines(cos(t), sin(t), col = "grey70")
  abline(h = 0, v = 0, col = "grey75", lty = 2)
  arrows(0, 0, coord[, 1], coord[, 2], length = .08, col = "#365B73")
  text(coord[, 1], coord[, 2], labels = rownames(coord), pos = 3, cex = .75)
})
print(sort(coord[, 1])); print(sort(coord[, 2]))
# Les oppositions se lisent par signe et amplitude ; une flèche courte est mal représentée sur ce plan.

# Q09. Calculer les contributions des variables (100 × rotation²) et leurs cos² sur le plan. Distinguer construction de l’axe et qualité de représentation.
ctr <- 100*acp$rotation^2; cos2_plan <- rowSums(coord[, 1:2]^2)
print(sort(ctr[, 1], decreasing = TRUE)); print(sort(cos2_plan))
stopifnot(max(abs(colSums(ctr)-100)) < 1e-8, all(cos2_plan <= 1+1e-8))
# Une variable peut être bien représentée sans être la principale contributrice à un axe.

# Q10. Tracer les régions et identifier celles aux coordonnées extrêmes. Calculer leurs cos² sur le plan (distance projetée / distance totale).
s <- acp$x
sauver_png(file.path(out, "regions.png"), carte(s, titre = "Régions : plan 1-2"))
print(sort(s[, 1])[c(1, nrow(s))]); print(sort(s[, 2])[c(1, nrow(s))])
cos2_ind <- rowSums(s[, 1:2]^2)/rowSums(s^2)
print(head(sort(cos2_ind)))
# Une région proche de l'origine peut être moyenne sur ces axes, sans l'être sur tous.

# Q11. Refaire sans réduction. Comparer les parts de variance, les corrélations des scores et les écarts-types initiaux. Ne pas comparer directement des signes arbitraires.
acp_nr <- prcomp(d, center = TRUE, scale. = FALSE)
print(rbind(reduite = part, non_reduite = acp_nr$sdev^2/sum(acp_nr$sdev^2)))
print(round(abs(cor(acp$x[, 1:2], acp_nr$x[, 1:2])), 2))
print(sapply(d, sd))
# Une différence traduit un changement de métrique ; elle n'est pas une erreur logicielle.

# Q12. Exporter un tableau d’aide à l’interprétation et rédiger trois phrases : axe 1, axe 2, limite de l’analyse.
aid <- data.frame(variable = rownames(coord), axe1 = coord[, 1], axe2 = coord[, 2],
                  ctr1 = ctr[, 1], ctr2 = ctr[, 2], cos2_plan = cos2_plan, row.names = NULL)
write.csv(aid, file.path(out, "variables_acp.csv"), row.names = FALSE)
for (k in 1:2) {
  ordre <- order(ctr[, k], decreasing = TRUE)[1:3]
  cat("Axe", k, ":", paste(rownames(ctr)[ordre], collapse = ", "),
      "(principales contributions) ; vérifier les signes.\n")
}
# Résumé exploratoire d'indicateurs régionaux historiques ; aucune causalité ni inférence individuelle.
