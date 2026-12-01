# Série 02 — Jour 08
# Régression logistique multivariée : ajustement et comparaison
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j08_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Un coefficient d'un modèle ajusté décrit une association conditionnelle aux autres prédicteurs. Une variation d'OR entre deux modèles logistiques ne mesure pas à elle seule une confusion ou une médiation : l'OR est non collapsible. Comparer les modèles emboîtés par test du rapport de vraisemblance sur les mêmes observations. L'AIC sert à une comparaison relative, pas à une validation du modèle.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j08"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Décrire l’échantillon, les références et la distribution de l’événement selon niveau d’études. Vérifier les cellules peu remplies.
print(nrow(a)); print(levels(a$sexe)); print(levels(a$niveau))
tab <- table(a$niveau, a$sport01); print(tab); print(round(prop.table(tab,1), 3)); print(which(tab < 5, arr.ind=TRUE))
# Cellules rares ou nulles : risque de coefficients instables et de séparation.

# Q02. Estimer trois modèles : sexe seul ; sexe et âge ; sexe, âge et niveau. Contrôler que les observations sont strictement les mêmes.
m1 <- glm(sport01 ~ sexe, family = binomial(), data = a)
m2 <- glm(sport01 ~ sexe + age10, family = binomial(), data = a)
m3 <- glm(sport01 ~ sexe + age10 + niveau, family = binomial(), data = a)
stopifnot(identical(rownames(model.frame(m1)), rownames(model.frame(m2))),
          identical(rownames(model.frame(m2)), rownames(model.frame(m3))))
print(sapply(list(m1,m2,m3), nobs))

# Q03. Inspecter model.matrix(m3) : intercept, indicatrices, âge. Faire le lien entre la référence et l’absence de colonne.
X <- model.matrix(m3); print(colnames(X)); print(head(X))
print(m3$xlevels)
# Les contrastes de traitement usuels codent la référence par des zéros pour les indicatrices du facteur.

# Q04. Construire le tableau des OR et des IC de Wald du modèle 3. Identifier une comparaison de niveau et son groupe de référence.
t3 <- table_or(m3); print(t3)
cat("Référence niveau :", levels(a$niveau)[1], "\n")
print(t3[grepl("^niveau", t3$terme), ])
# Chaque OR de niveau compare une modalité à la référence pour le même âge et le même sexe.

# Q05. Comparer l’OR de sexe entre les trois modèles. Écrire une interprétation qui tient compte de la non-collapsibilité.
terme <- names(coef(m1))[2]
print(sapply(list(brut=m1, age=m2, ajuste=m3), function(m) exp(coef(m)[terme])))
# Une variation de l'OR conditionnel peut provenir de la structure des associations ou de la non-collapsibilité.
# Il serait incorrect de la traduire en pourcentage de l'effet expliqué sans hypothèses supplémentaires.

# Q06. Comparer les modèles emboîtés par rapport de vraisemblance et par AIC. Quel modèle est favorisé par chaque critère ?
print(anova(m1, m2, m3, test = "Chisq")); print(AIC(m1, m2, m3))
# Le test compare les déviances sous les hypothèses du modèle ; l'AIC pénalise le nombre de paramètres.
# Ni l'un ni l'autre ne prouve la bonne spécification ou une interprétation causale.

# Q07. Tester le niveau d’études dans son ensemble par comparaison m2/m3. Pourquoi ne pas se limiter à une valeur-p par modalité ?
print(anova(m2, m3, test = "Chisq"))
# Le facteur entier comporte plusieurs coefficients ; le test global examine leur ajout conjoint.

# Q08. Vérifier convergence, coefficients finis et probabilités estimées. Repérer des signes d’instabilité sans fixer un seuil universel.
print(m3$converged); print(range(fitted(m3))); print(coef(summary(m3)))
stopifnot(m3$converged, all(is.finite(coef(m3))))
# Très grands coefficients/SE, quasi-probabilités 0 ou 1 ou avertissement : examiner la séparation et les cellules rares.

# Q09. Tracer les probabilités prédites par groupes d’âge observés et comparer aux proportions empiriques (avec effectifs). Que vérifie cette comparaison ?
a$classe_age <- cut(a$age, breaks = c(-Inf,30,45,60,Inf), right = FALSE)
cal <- aggregate(cbind(observe = a$sport01, predit = fitted(m3)) ~ classe_age, a, mean)
cal$n <- as.integer(table(a$classe_age)[as.character(cal$classe_age)])
print(cal)
sauver_png(file.path(out, "controle_age.png"), {
 plot(seq_len(nrow(cal)), cal$observe, ylim=c(0,1), xaxt="n", pch=19, xlab="Âge", ylab="Proportion")
 axis(1, at=seq_len(nrow(cal)), labels=cal$classe_age); points(cal$predit, pch=17, col="#365B73")
 legend("topright", c("Observé", "Prédit"), pch=c(19,17), col=c("black", "#365B73"))
})
# Contrôle descriptif interne par âge ; ce n'est pas une validation externe.

# Q10. Ajouter un terme quadratique d’âge. Comparer les deux modèles sur le même échantillon, sans interpréter isolément le terme linéaire.
mq <- update(m3, . ~ . + I(age10^2))
print(anova(m3, mq, test="Chisq")); print(AIC(m3,mq))
# Avec une courbure, la pente du logit dépend de l'âge ; privilégier des profils prédits.

# Q11. Repérer les observations influentes via Cook. Estimer le modèle sans les cinq premières et comparer les OR. Ne pas supprimer sans justification.
ix <- order(cooks.distance(m3), decreasing=TRUE)[1:5]
print(data.frame(id=a$id[ix], cook=cooks.distance(m3)[ix]))
ms <- glm(formula(m3), family=binomial(), data=a[-ix, ])
print(cbind(complet=exp(coef(m3)), sensibilite=exp(coef(ms))))
# Sensibilité conditionnelle à cette règle ; vérifier si les observations sont des erreurs ou des cas valides.

# Q12. Exporter les trois tableaux de résultats et rédiger une conclusion sur l’ajustement, l’incertitude et les limites.
res <- do.call(rbind, lapply(seq_along(list(m1,m2,m3)), function(i) {
  z <- table_or(list(m1,m2,m3)[[i]]); z$modele <- paste0("M",i); z$n <- nrow(a); z
}))
write.csv(res, file.path(out, "modeles.csv"), row.names=FALSE)
print(res[res$terme==terme, ])
# Présenter l'OR avec son intervalle et la référence. Rappeler la non-collapsibilité,
# la sélection en cas complets et l'impossibilité d'interprétation causale.
