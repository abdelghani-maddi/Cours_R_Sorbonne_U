# Série 02 — Jour 06
# Régression linéaire : une réponse quantitative
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j06_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# On étudie le nombre d'heures quotidiennes passées devant la télévision. Une régression linéaire estime une moyenne conditionnelle ; la pente est exprimée en unités de la réponse par unité du prédicteur. L'âge est exprimé par décennies autour de 40 ans. Les coefficients ajustés décrivent des associations à covariables fixées, non des effets causaux. Examiner résidus et observations influentes ; les heures sont bornées et peuvent être asymétriques.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j06"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Préparer une base de cas complets sur heures.tv, âge, sexe, niveau d’études. Créer age10 = (age − 40)/10. Vérifier les références et effectifs.
a <- data.frame(id = d$id, tv = d$heures.tv, age = d$age, age10 = (d$age-40)/10,
                sexe = factor(d$sexe, ordered = FALSE), niveau = factor(d$nivetud, ordered = FALSE))
a <- droplevels(a[complete.cases(a), ])
print(c(n = nrow(a), exclus = nrow(d)-nrow(a))); print(levels(a$sexe)); print(levels(a$niveau))
print(summary(a$tv))
# À 40 ans, age10 vaut zéro ; un écart de 1 représente dix ans.

# Q02. Décrire la relation brute entre âge et télévision : corrélation, nuage de points, distribution de la réponse. Pourquoi la corrélation ne résume-t-elle pas tout ?
print(cor(a$age, a$tv)); print(summary(a$tv))
set.seed(2026)
sauver_png(file.path(out, "nuage.png"), plot(jitter(a$age), jitter(a$tv), pch = 16, cex = .5,
  col = rgb(.2, .4, .5, .25), xlab = "Âge", ylab = "Heures/jour"))
# Le jitter ne modifie que le graphique. La corrélation linéaire ne décrit pas la courbure ni l'hétéroscédasticité.

# Q03. Estimer tv ~ age10. Interpréter intercept et pente en heures par décennie. Calculer la même pente en minutes.
m1 <- lm(tv ~ age10, data = a); print(summary(m1))
cat("Moyenne estimée à 40 ans :", round(coef(m1)[1], 2), "h/jour\n")
cat("Différence par décennie :", round(coef(m1)[2], 3), "h, soit", round(60*coef(m1)[2], 1), "min\n")
# Le modèle suppose une pente constante sur la plage observée.

# Q04. Retrouver la pente par covariance/variance. Vérifier que la moyenne des résidus est proche de zéro.
pente <- cov(a$tv, a$age10)/var(a$age10)
stopifnot(abs(pente-coef(m1)[2]) < 1e-10, abs(mean(resid(m1))) < 1e-10)
print(pente)

# Q05. Estimer le modèle ajusté pour sexe et niveau. Afficher les coefficients et leurs intervalles de confiance. Lire la première référence.
m2 <- lm(tv ~ age10 + sexe + niveau, data = a)
print(coef(summary(m2))); print(confint(m2)); print(m2$xlevels)
# Un coefficient de facteur compare une modalité à sa référence, à âge et autres variables fixés.

# Q06. Comparer les deux pentes d’âge sur exactement le même échantillon. Pourquoi un changement de coefficient n’établit-il pas une médiation ?
stopifnot(identical(rownames(model.frame(m1)), rownames(model.frame(m2))))
print(c(brut = coef(m1)["age10"], ajuste = coef(m2)["age10"]))
# Les variables ajoutées peuvent être associées à la réponse et à l'âge. Ce n'est pas une identification causale.

# Q07. Comparer R², R² ajusté et test F des modèles emboîtés. Que mesure un R² de 0,10 ?
print(rbind(simple = c(R2 = summary(m1)$r.squared, R2adj = summary(m1)$adj.r.squared),
 ajuste = c(R2 = summary(m2)$r.squared, R2adj = summary(m2)$adj.r.squared)))
print(anova(m1, m2))
# R2 = .10 signifierait 10 % de la somme des carrés totale expliquée dans cet échantillon ; pas 10 % d'individus prédits.

# Q08. Prédire la moyenne pour deux âges (30 et 60 ans) à sexe et niveau de référence identiques. Calculer la différence.
nd <- data.frame(age10 = (c(30, 60)-40)/10,
 sexe = factor(rep(levels(a$sexe)[1], 2), levels = levels(a$sexe)),
 niveau = factor(rep(levels(a$niveau)[1], 2), levels = levels(a$niveau)))
p <- predict(m2, newdata = nd, interval = "confidence")
print(cbind(age = c(30, 60), p)); print(diff(p[, "fit"]))
# Il s'agit d'une moyenne conditionnelle estimée, pas de l'heure exacte d'une personne.

# Q09. Comparer intervalle de confiance de la moyenne et intervalle de prédiction individuelle pour les mêmes profils.
print(predict(m2, newdata = nd, interval = "prediction"))
# L'intervalle de prédiction inclut la variabilité résiduelle et est plus large sous les hypothèses du modèle.

# Q10. Exporter résidus vs valeurs ajustées et graphique Q-Q. Identifier ce que chaque graphique permet de diagnostiquer.
sauver_png(file.path(out, "diagnostic.png"), { par(mfrow = c(1,2)); plot(m2, which = 1:2) })
print(summary(resid(m2)))
# Résidus-ajustés : courbure, variance non constante. Q-Q : écarts à la normalité des résidus.
# Les coefficients OLS n'exigent pas la normalité pour être calculés ; l'inférence classique est plus exigeante.

# Q11. Repérer les cinq plus grandes distances de Cook, puis ajuster une variante sans ces observations. Pourquoi ne pas les supprimer automatiquement ?
ix <- order(cooks.distance(m2), decreasing = TRUE)[1:5]
print(data.frame(id = a$id[ix], cook = cooks.distance(m2)[ix]))
m3 <- lm(tv ~ age10 + sexe + niveau, data = a[-ix, ])
print(cbind(complet = coef(m2), sensibilite = coef(m3)))
# Un point influent peut être valide ; examiner les observations et présenter la sensibilité.

# Q12. Exporter un tableau de coefficients et rédiger un résultat avec unité, échantillon, intervalle et réserve méthodologique.
b <- coef(summary(m2)); ic <- confint(m2)
write.csv(data.frame(terme = rownames(b), coefficient = b[, 1], bas = ic[, 1], haut = ic[, 2],
                     p = b[, 4]), file.path(out, "coefficients.csv"), row.names = FALSE)
cat(sprintf("Sur %d cas complets, une décennie supplémentaire est associée à %.2f h/jour (IC95%% %.2f ; %.2f), à sexe et niveau fixés.\n",
 nrow(a), coef(m2)["age10"], ic["age10", 1], ic["age10", 2]))
# Réserve : modèle linéaire de moyenne, données anciennes, non pondérées, association non causale.
