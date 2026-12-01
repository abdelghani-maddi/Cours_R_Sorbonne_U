# Série 02 — Jour 10
# Dossier de synthèse : les pratiques de loisirs et leurs différenciations sociales
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 5 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j10_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Question proposée : comment les pratiques de loisirs s'organisent-elles entre elles, et comment la pratique sportive est-elle associée à l'âge, au sexe et au niveau d'études dans l'extrait Histoire de vie 2003 ? L'ACM décrit une structure multivariée ; la régression répond à une autre question, celle d'une association conditionnelle pour une réponse définie. On ne doit pas introduire dans une régression de sport un axe construit avec sport comme prédicteur sans justification : ce serait une fuite de l'information de la réponse.
# Travail à rendre : script autonome, diagnostic des exclusions, tableau de l'ACM, carte, tableau des OR, figure des probabilités et note de 500 à 700 mots. Les deux méthodes doivent répondre à des questions distinctes. Les résultats proposés dans le corrigé constituent une trame de contrôle ; la note rédigée appartient à l'étudiant.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j10"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Énoncer deux questions empiriques, les variables retenues et l’unité d’observation. Définir la population analysée, l’événement et les limites de l’extrait.
# Q1 : quelles oppositions structurent les cinq pratiques de loisirs ?
# Q2 : quels contrastes de pratique sportive sont associés à âge, sexe et niveau d'études ?
# Individu enquêté en 2003 ; événement = pratique sportive pour le plaisir dans les 12 derniers mois.
# Extrait non représentatif à lui seul ; analyses non pondérées et non causales.
print(dim(d)); print(pratiques)

# Q02. Construire un tableau des manquants et deux échantillons : ACM actifs + supplémentaires ; logistique complet. Quantifier et justifier les écarts d’effectifs.
v <- unique(c(pratiques,"age","sexe","nivetud"))
audit <- data.frame(variable=v, manquants=colSums(is.na(d[v])), row.names=NULL)
ok <- complete.cases(d[v]); acm_d <- d[ok, ]; log_d <- base_logit(d)
bilan <- data.frame(analyse=c("ACM", "Logistique"), n=c(nrow(acm_d),nrow(log_d)), exclus=nrow(d)-c(nrow(acm_d),nrow(log_d)))
print(audit); print(bilan)
write.csv(audit,file.path(out,"manquants.csv"),row.names=FALSE); write.csv(bilan,file.path(out,"effectifs.csv"),row.names=FALSE)
# Les ensembles de variables diffèrent ; des écarts d'effectifs sont possibles.

# Q03. Décrire les cinq pratiques et le niveau d’études pour les échantillons utilisés. Vérifier l’événement binaire et les références.
for (v in pratiques) print(round(prop.table(table(acm_d[[v]])),3))
print(table(log_d$niveau,log_d$sport01)); print(levels(log_d$sexe)); print(levels(log_d$niveau))
print(mean(log_d$sport01))

# Q04. Construire l’ACM sur les cinq pratiques, avec âge, sexe et niveau comme variables supplémentaires. Vérifier les colonnes actives et les valeurs propres.
x <- base_acm(acm_d)
x <- cbind(x,age=acm_d$age,sexe=factor(acm_d$sexe,ordered=FALSE),niveau=factor(acm_d$nivetud,ordered=FALSE))
x <- droplevels(x); print(names(x))
acm <- FactoMineR::MCA(x,quanti.sup=6,quali.sup=7:8,ncp=3,graph=FALSE)
print(acm$eig); print(acm$quanti.sup$coord)

# Q05. Exporter une carte et un tableau des modalités : coordonnées, contributions, cos². Nommer les deux axes en justifiant les choix.
ct <- data.frame(modalite=rownames(acm$var$coord), axe1=acm$var$coord[,1],axe2=acm$var$coord[,2],
 ctr1=acm$var$contrib[,1],ctr2=acm$var$contrib[,2],cos2_plan=rowSums(acm$var$cos2[,1:2]),row.names=NULL)
write.csv(ct,file.path(out,"modalites.csv"),row.names=FALSE)
sauver_png(file.path(out,"acm.png"),carte(acm$var$coord,titre="Structure des pratiques de loisirs"))
print(head(ct[order(ct$ctr1,decreasing=TRUE),],4)); print(head(ct[order(ct$ctr2,decreasing=TRUE),],4))
# Utiliser les oppositions effectivement observées, pas un nom préétabli par le corrigé.

# Q06. Examiner les positions supplémentaires de sexe, niveau d’études et âge. Rédiger une phrase distincte de l’interprétation des axes actifs.
print(acm$quali.sup$coord); print(acm$quanti.sup$coord)
write.csv(acm$quali.sup$coord,file.path(out,"supplementaires.csv"))
# Ces caractéristiques sont projetées sur une structure déjà construite ; elles n'en définissent pas les axes.

# Q07. Estimer un modèle logistique brut avec sexe et un ajusté avec âge et niveau. Expliquer pourquoi on n’utilise pas comme prédicteur l’axe ACM construit avec sport.
m0 <- glm(sport01~sexe,data=log_d,family=binomial())
m1 <- glm(sport01~sexe+age10+niveau,data=log_d,family=binomial())
stopifnot(nobs(m0)==nobs(m1),m1$converged)
# Le score ACM incluant sport dépend mécaniquement de la réponse ; il crée une fuite d'information.

# Q08. Exporter les OR et IC des deux modèles avec leurs références et effectifs. Choisir deux coefficients à commenter.
a0 <- table_or(m0); a0$modele <- "brut"; a0$n <- nobs(m0)
a1 <- table_or(m1); a1$modele <- "ajuste"; a1$n <- nobs(m1)
refs <- data.frame(variable=c("sexe","niveau"),reference=c(levels(log_d$sexe)[1],levels(log_d$niveau)[1]))
write.csv(rbind(a0,a1),file.path(out,"or.csv"),row.names=FALSE); write.csv(refs,file.path(out,"references.csv"),row.names=FALSE)
print(a1); print(refs)

# Q09. Produire une figure des probabilités prédites selon l’âge et le sexe, au niveau de référence, en restant dans le support commun.
pl <- sapply(split(log_d$age,log_d$sexe),range)
ref <- levels(log_d$niveau)[1]
g <- expand.grid(age=seq(max(pl[1,]),min(pl[2,]),length.out=80),sexe=levels(log_d$sexe),niveau=ref,stringsAsFactors=FALSE)
g$age10 <- (g$age-40)/10; g$sexe <- factor(g$sexe,levels=levels(log_d$sexe)); g$niveau <- factor(g$niveau,levels=levels(log_d$niveau))
eta <- predict(m1,g,type="link",se.fit=TRUE); g$p <- plogis(eta$fit); g$bas <- plogis(eta$fit-1.96*eta$se.fit); g$haut <- plogis(eta$fit+1.96*eta$se.fit)
sauver_png(file.path(out,"probas.png"),{
 plot(range(g$age),c(0,1),type="n",xlab="Âge",ylab="Probabilité estimée",sub=paste("Niveau :",ref))
 for(i in 1:2){z<-g[g$sexe==levels(g$sexe)[i],]; lines(z$age,z$p,col=i,lwd=2); lines(z$age,z$bas,col=i,lty=2); lines(z$age,z$haut,col=i,lty=2)}
 legend("topright",levels(g$sexe),col=1:2,lwd=2,bty="n")
}); write.csv(g,file.path(out,"predictions.csv"),row.names=FALSE)
# Les différences de probabilité peuvent varier avec l'âge même avec un logit additif.

# Q10. Effectuer un contrôle de sensibilité par méthode : ACM sans cuisine sur le même échantillon ; modèle logistique avec âge quadratique. Comparer les résultats.
xx <- x[, pratiques[pratiques!="cuisine"],drop=FALSE]
acm2 <- FactoMineR::MCA(xx,ncp=3,graph=FALSE)
print(abs(cor(acm$ind$coord,acm2$ind$coord)))
m2 <- update(m1,.~.+I(age10^2)); print(anova(m1,m2,test="Chisq")); print(AIC(m1,m2))
# Le sens des axes est arbitraire. La courbure est un choix de spécification, pas une preuve de causalité.

# Q11. Préparer une note de 500 à 700 mots : question, données, résultats de l’ACM, résultats du modèle, limites. Distinguer les deux types de preuve.
# Trame (à développer avec les valeurs calculées et les figures) :
# 1. Question et échantillons, millésime, exclusion, pondération.
# 2. ACM : inertie brute, contributions, cos², opposition des modalités et projection des caractéristiques sociales.
# 3. Modèle : événement, références, OR et IC, au moins deux probabilités comparables.
# 4. Sensibilités ; pas d'inférence nationale, pas de causalité, limites du support.
# Le corrigé ne fixe pas de noms d'axes sans examen des sorties.
cat("Effectifs :",nrow(acm_d),nrow(log_d),"; inertie du plan :",sum(acm$eig[1:2,2]),"%\n")
print(a1)

# Q12. Terminer le dossier : exporter les données préparées et la session R, vérifier les fichiers produits, redémarrer R et réexécuter le script.
saveRDS(list(acm=x,logit=log_d),file.path(out,"donnees_preparees.rds"))
writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
stopifnot(file.exists(file.path(out,c("acm.png","or.csv","probas.png","effectifs.csv","donnees_preparees.rds","sessionInfo.txt"))))
print(list.files(out))
# La note rédigée séparément doit être jointe par l'étudiant.
