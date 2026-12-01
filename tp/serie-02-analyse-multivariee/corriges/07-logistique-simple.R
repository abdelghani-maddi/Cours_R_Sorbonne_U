# Série 02 — Jour 07
# Régression logistique : probabilité, cote et odds ratio
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j07_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# La réponse binaire vaut 1 si la personne a pratiqué une activité physique pour le plaisir au cours des 12 derniers mois. Une probabilité p se situe entre 0 et 1 ; la cote (odds) vaut p/(1-p), le logit vaut log(p/(1-p)). Dans un modèle logistique, le prédicteur linéaire porte sur le logit, non sur la probabilité. exp(beta) est un rapport de cotes, pas un rapport de probabilités. Dans les comparaisons de modèles, utiliser les mêmes cas complets.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j07"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Vérifier le codage de l’événement, les effectifs et les modalités de sexe. Identifier les dénominateurs.
print(table(a$sport01)); print(table(a$sexe)); print(mean(a$sport01))
stopifnot(all(a$sport01 %in% 0:1))
# L'événement est sport = oui ; le dénominateur est le nombre de cas complets retenus.

# Q02. Pour deux groupes fictifs ayant des probabilités 0,20 et 0,40, calculer différence de probabilités, rapport de probabilités et OR.
p <- c(.20, .40); odds <- p/(1-p)
print(c(diff_pp = 100*diff(p), ratio_prob = p[2]/p[1], OR = odds[2]/odds[1]))
# 20 points, risque relatif 2 et OR = 8/3 : trois mesures différentes.

# Q03. Transformer ces deux probabilités en logits puis revenir aux probabilités avec plogis. Vérifier la réversibilité.
eta <- qlogis(p); print(eta); print(plogis(eta))
stopifnot(isTRUE(all.equal(plogis(eta), p)))

# Q04. Estimer un modèle sans prédicteur. Vérifier que l’intercept transformé restitue la proportion observée.
m0 <- glm(sport01 ~ 1, data = a, family = binomial())
print(coef(m0)); print(plogis(coef(m0)))
stopifnot(abs(plogis(coef(m0))-mean(a$sport01)) < 1e-7)

# Q05. Construire le tableau sexe × sport et calculer la proportion et la cote pour chaque groupe. Indiquer le groupe de référence.
tab <- table(a$sexe, a$sport01); print(tab)
proba <- prop.table(tab, 1)[, "1"]; cote <- tab[, "1"]/tab[, "0"]
print(data.frame(p = proba, cote = cote)); print(levels(a$sexe)[1])

# Q06. Calculer l’OR brut du deuxième groupe par rapport au premier. Estimer glm(sport01 ~ sexe) et vérifier exp(beta).
or_manuel <- unname(cote[2]/cote[1])
m1 <- glm(sport01 ~ sexe, data = a, family = binomial())
print(c(manuel = or_manuel, modele = exp(unname(coef(m1)[2]))))
stopifnot(abs(or_manuel-exp(coef(m1)[2])) < 1e-6)

# Q07. Afficher l’OR, son IC à 95 % et la valeur-p (Wald). Pourquoi un IC qui inclut 1 n’établit-il pas l’égalité des groupes ?
print(table_or(m1))
# Un intervalle contenant 1 ne permet pas de rejeter l'absence d'association au seuil considéré ;
# il contient généralement aussi des rapports de cotes différents de 1.

# Q08. Prédire une probabilité pour chaque groupe ; comparer aux proportions du tableau. Pourquoi sont-elles identiques ici ?
nd <- data.frame(sexe = factor(levels(a$sexe), levels = levels(a$sexe)))
pp <- predict(m1, newdata = nd, type = "response")
print(cbind(nd, p_pred = pp, p_obs = unname(proba)))
stopifnot(max(abs(pp-unname(proba))) < 1e-6)
# Un modèle avec seulement un facteur binaire est saturé pour ces deux proportions.

# Q09. Changer la référence de sexe et réestimer. Vérifier le rapport réciproque et la stabilité des probabilités ajustées.
a2 <- a; a2$sexe <- relevel(a2$sexe, ref = levels(a$sexe)[2])
m1b <- glm(sport01 ~ sexe, data = a2, family = binomial())
print(c(OR_initial = exp(coef(m1)[2]), OR_inverse = exp(coef(m1b)[2])))
stopifnot(abs(coef(m1)[2]+coef(m1b)[2]) < 1e-6,
 max(abs(fitted(m1)-fitted(m1b))) < 1e-6)

# Q10. Estimer un modèle avec age10 seul. Interpréter OR par décennie et calculer l’OR pour 20 ans.
ma <- glm(sport01 ~ age10, data = a, family = binomial())
print(table_or(ma)); print(exp(2*coef(ma)["age10"]))
# Le rapport de cotes de deux profils séparés de 20 ans est exp(2 beta) si le logit est linéaire.

# Q11. Calculer les probabilités à 30, 40 et 60 ans. Tracer la courbe sur la plage d’âge observée. Le même OR produit-il la même différence en points ?
nd_age <- data.frame(age10 = (c(30,40,60)-40)/10)
print(data.frame(age = c(30,40,60), p = predict(ma, nd_age, type = "response")))
g <- data.frame(age = seq(min(a$age), max(a$age), length.out = 120)); g$age10 <- (g$age-40)/10
g$p <- predict(ma, newdata = g, type = "response")
sauver_png(file.path(out, "courbe_age.png"), plot(g$age, g$p, type = "l", ylim = c(0,1), xlab = "Âge", ylab = "Probabilité estimée"))
# Non. Le lien inverse est non linéaire : la différence dépend du niveau initial de probabilité.

# Q12. Exporter les coefficients et les probabilités par sexe ; rédiger une phrase sans employer « x fois plus de chances » de façon ambiguë.
write.csv(table_or(m1), file.path(out, "or_sexe.csv"), row.names = FALSE)
write.csv(cbind(nd, probabilite = pp), file.path(out, "probas_sexe.csv"), row.names = FALSE)
cat(sprintf("Dans cet extrait (%d cas complets), la cote estimée de pratique pour %s vaut %.2f fois celle de %s.\n",
 nrow(a), levels(a$sexe)[2], exp(coef(m1)[2]), levels(a$sexe)[1]))
cat(sprintf("Les proportions sont %.1f %% et %.1f %%. Association brute, non causale.\n", 100*pp[2], 100*pp[1]))
