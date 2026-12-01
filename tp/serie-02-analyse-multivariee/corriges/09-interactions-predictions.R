# Série 02 — Jour 09
# Probabilités prédites, standardisation et interactions
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j09_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Une interaction âge × sexe permet à la pente du logit de différer selon le groupe. Dans un modèle sans interaction sur le logit, les écarts de probabilité peuvent déjà varier avec l'âge. Le coefficient d'interaction ne suffit donc pas pour interpréter l'interaction sur l'échelle des probabilités. Présenter des profils comparables, leur incertitude et le support observé. Les probabilités standardisées décrivent un contraste ajusté sous le modèle, non un effet causal.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j09"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Construire les modèles additif et avec interaction âge × sexe, ajustés sur le niveau. Examiner la formule et les coefficients.
m0 <- glm(sport01 ~ age10 + sexe + niveau, data=a, family=binomial())
m1 <- glm(sport01 ~ age10*sexe + niveau, data=a, family=binomial())
print(formula(m1)); print(table_or(m1)); print(m1$xlevels)
# L'effet principal de sexe est conditionnel à age10=0, donc à 40 ans.

# Q02. Comparer les modèles par test de rapport de vraisemblance. Interpréter le coefficient d’interaction comme rapport de deux OR par décennie.
print(anova(m0,m1,test="Chisq"))
inter <- grep(":", names(coef(m1)), value=TRUE)
print(c(terme=inter, rapport_OR=exp(coef(m1)[inter])))
# Il s'agit du ratio des rapports de cotes par décennie, non d'une différence de probabilité.

# Q03. Calculer les OR d’âge par décennie dans les deux groupes. Retrouver la somme des coefficients sur l’échelle du logit.
b <- coef(m1); print(setNames(exp(c(b["age10"], b["age10"]+b[inter])), levels(a$sexe)))
# Groupe de référence : exp(beta_age). Autre groupe : exp(beta_age + beta_interaction).

# Q04. Examiner la plage d’âge par sexe. Définir une grille de valeurs dans leur support commun. Fixer le niveau d’études à une modalité réellement observée.
plages <- sapply(split(a$age,a$sexe), range); print(plages)
lo <- max(plages[1,]); hi <- min(plages[2,]); stopifnot(lo<hi)
ref <- levels(a$niveau)[1]
g <- expand.grid(age=seq(lo,hi,length.out=80), sexe=levels(a$sexe), niveau=ref, stringsAsFactors=FALSE)
g$age10 <- (g$age-40)/10; g$sexe <- factor(g$sexe,levels=levels(a$sexe))
g$niveau <- factor(g$niveau, levels=levels(a$niveau))
print(head(g)); print(table(a$sexe, a$niveau)[, ref])
# Le support marginal commun ne garantit pas des effectifs suffisants pour chaque combinaison âge-sexe-niveau.

# Q05. Calculer les prédictions du modèle additif et du modèle avec interaction. Vérifier que les probabilités se situent dans [0,1].
g$p0 <- predict(m0,newdata=g,type="response"); g$p1 <- predict(m1,newdata=g,type="response")
stopifnot(all(g$p0>=0 & g$p0<=1), all(g$p1>=0 & g$p1<=1))
print(head(g))

# Q06. Construire les IC ponctuels à 95 % pour les probabilités du modèle avec interaction en passant par l’échelle du logit.
eta <- predict(m1,newdata=g,type="link",se.fit=TRUE)
g$bas <- plogis(eta$fit-qnorm(.975)*eta$se.fit); g$haut <- plogis(eta$fit+qnorm(.975)*eta$se.fit)
stopifnot(all(g$bas<=g$p1 & g$p1<=g$haut))
# IC pour la probabilité moyenne conditionnelle ; pas un intervalle de prédiction individuel ni une bande simultanée.

# Q07. Tracer les deux courbes du modèle avec interaction et leurs IC. Indiquer le niveau d’études fixé et les références.
sauver_png(file.path(out,"interaction.png"), {
 plot(range(g$age),c(0,1),type="n",xlab="Âge",ylab="Probabilité estimée",main="Interaction âge-sexe",sub=paste("Niveau fixé :",ref))
 cols <- c("#365B73","#9B532C")
 for (i in seq_along(levels(g$sexe))) {
  z <- g[g$sexe==levels(g$sexe)[i], ]; z <- z[order(z$age),]
  polygon(c(z$age,rev(z$age)),c(z$bas,rev(z$haut)),border=NA,col=adjustcolor(cols[i],alpha.f=.18))
  lines(z$age,z$p1,col=cols[i],lwd=2)
 }
 legend("topright",levels(g$sexe),col=cols,lwd=2,bty="n")
})
# Les bandes sont ponctuelles ; le chevauchement n'est pas un test de la différence entre les groupes.

# Q08. À trois âges dans le support commun, calculer l’écart de probabilité en points dans chaque modèle. Pourquoi l’écart peut-il varier dans m0 ?
ages <- as.numeric(quantile(g$age,c(.25,.5,.75)))
nd <- expand.grid(age=ages,sexe=levels(a$sexe),niveau=ref, stringsAsFactors=FALSE)
nd$age10 <- (nd$age-40)/10; nd$sexe <- factor(nd$sexe,levels=levels(a$sexe)); nd$niveau <- factor(nd$niveau,levels=levels(a$niveau))
nd$p0 <- predict(m0,nd,type="response"); nd$p1 <- predict(m1,nd,type="response")
ecart <- function(p) 100*(p[4:6]-p[1:3])
print(data.frame(age=ages, ecart_additif=ecart(nd$p0), ecart_interaction=ecart(nd$p1)))
# Le lien logistique est non linéaire, même lorsque le logit est additif.

# Q09. Calculer l’IC d’un écart de probabilité à l’âge médian, par méthode delta à partir de la matrice de variance-covariance. Pourquoi ne pas soustraire les bornes des IC ?
z <- nd[nd$age==ages[2],]
Z <- model.matrix(delete.response(terms(m1)),z,contrasts.arg=m1$contrasts,xlev=m1$xlevels)
Z <- Z[, names(coef(m1)), drop=FALSE]
p <- predict(m1,z,type="response")
grad <- p[2]*(1-p[2])*Z[2,]-p[1]*(1-p[1])*Z[1,]
se <- sqrt(drop(t(grad)%*%vcov(m1)%*%grad)); diffp <- p[2]-p[1]
print(100*c(ecart=diffp,bas=diffp-qnorm(.975)*se,haut=diffp+qnorm(.975)*se))
# Les deux prédictions partagent les mêmes paramètres et sont corrélées ; l'IC delta est approximatif.

# Q10. Calculer des probabilités moyennes standardisées sur la distribution observée d’âge et de niveau, pour chaque modalité de sexe. Comparer aux proportions brutes.
standard <- sapply(levels(a$sexe),function(s) {
 z <- a; z$sexe <- factor(rep(s,nrow(z)),levels=levels(a$sexe))
 mean(predict(m1,z,type="response"))
})
brut <- tapply(a$sport01,a$sexe,mean); print(cbind(brut,standardise=standard))
# On applique chaque profil de groupe à la même distribution des autres covariables.
# Contraste descriptif dépendant du modèle et du support ; pas une intervention causale.

# Q11. Exporter les prédictions et le tableau des probabilités standardisées. Vérifier l’alignement des noms et l’ordre des modalités.
write.csv(g,file.path(out,"courbes.csv"),row.names=FALSE)
stopifnot(identical(names(standard),as.character(dimnames(brut)[[1]])))
write.csv(data.frame(sexe=names(brut), brut=as.numeric(brut), standardise=as.numeric(standard)),
 file.path(out,"standardisation.csv"),row.names=FALSE)

# Q12. Rédiger un résultat en distinguant interaction sur le logit, écart de probabilité, incertitude et limites de l’échantillon.
print(anova(m0,m1,test="Chisq"))
cat("Écart standardisé (points) :", round(100*diff(standard),1), "\n")
# Dire pour quel groupe la cote augmente ou diminue plus fortement avec l'âge,
# puis décrire les différences de probabilité à des âges et un niveau précisés.
# Ne pas déduire une interaction significative du seul chevauchement de bandes ; ne pas conclure causalement.
