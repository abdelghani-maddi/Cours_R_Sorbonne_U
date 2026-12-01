# SERIE 01 BIS — JOUR 06 — Dépendance des observations et stratification
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 3 h 30. À rendre : tableau avant/après, tests appariés et tableaux stratifiés.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j06"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Créer un jeu fictif avant/après avec le même id et deux mesures, puis identifier l'unité d'observation et la clé.
set.seed(612)
p <- tibble(id=1:160,avant=rnorm(160,10,3))
p$apres <- p$avant+rnorm(160,.8,1.8)
p$pratique_avant <- rbinom(160,1,.4)
p$pratique_apres <- ifelse(runif(160)<.2,1L-p$pratique_avant,p$pratique_avant)
p$apres[1:8] <- NA_real_; p$pratique_apres[1:5] <- NA_integer_
stopifnot(!anyDuplicated(p$id))
# Une ligne de p = une personne ; les deux mesures sont liées.

# Q02. Passer les mesures en long. Vérifier clé id × temps et cas complets appariés pour la mesure continue.
a <- p |> filter(!is.na(avant),!is.na(apres))
long <- a |> select(id,avant,apres) |> pivot_longer(-id,names_to="temps",values_to="score") |>
 mutate(temps=factor(temps,levels=c("avant","apres")))
stopifnot(!anyDuplicated(long[c("id","temps")]),all(table(long$id)==2))
print(c(individus=nrow(a),lignes=nrow(long)))

# Q03. Décrire les mesures avec tbl_summary, puis décrire les changements individuels. Pourquoi deux moyennes ne donnent-elles pas la dispersion des changements ?
t_pair <- tbl_summary(long,by=temps,include=score,type=score~"continuous",statistic=score~"{mean} ({sd})")
print(t_pair); print(summary(a$apres-a$avant))
# Les variations individuelles tiennent compte de la covariance avant/après.

# Q04. Ajouter le test t apparié avec group=id ; vérifier avec t.test(paired=TRUE) sur les vecteurs alignés.
t_pair_p <- t_pair |> add_p(test=score~"paired.t.test",group=id)
print(t_pair_p)
tt <- t.test(a$avant,a$apres,paired=TRUE); print(tt)
stopifnot(isTRUE(all.equal(p_brute(t_pair_p,"score"),tt$p.value)))

# Q05. Comparer le test indépendant sur les mêmes mesures au test apparié. Expliquer pourquoi les deux p-values diffèrent.
print(t.test(score~temps,long))
print(tt); print(c(correlation=cor(a$avant,a$apres)))
# Le test indépendant ne modélise pas la corrélation des observations ; il n'est pas approprié ici.

# Q06. Calculer le changement moyen et son IC dans le sens après − avant. Ajouter un tableau descriptif de la différence et son IC.
a$changement <- a$apres-a$avant
t_ch <- tbl_summary(a,include=changement,type=changement~"continuous",statistic=changement~"{mean} ({sd})") |> add_ci()
print(t_ch); print(t.test(a$changement)$conf.int)
# Avant/après sans groupe de comparaison ne suffit pas à attribuer un changement à une intervention.

# Q07. Pour l'événement binaire, construire les transitions avant/après et appliquer McNemar sur les paires renseignées. Repérer les discordances.
b <- p |> filter(!is.na(pratique_avant),!is.na(pratique_apres))
tab <- table(factor(b$pratique_avant,levels=0:1),factor(b$pratique_apres,levels=0:1))
print(tab); print(mcnemar.test(tab,correct=FALSE))
# Le test compare les deux transitions discordantes, et non les deux marges comme des échantillons indépendants.

# Q08. Représenter les transitions avec tbl_cross et comparer le test apparié en format long avec add_p(group=id).
t_trans <- tbl_cross(b,row=pratique_avant,col=pratique_apres,percent="row")
long_b <- b |> select(id,pratique_avant,pratique_apres) |> pivot_longer(-id,names_to="temps",values_to="sport") |>
 mutate(temps=factor(temps,levels=c("pratique_avant","pratique_apres")))
t_bin <- tbl_summary(long_b,by=temps,include=sport,type=sport~"dichotomous",value=sport~1) |>
 add_p(test=sport~"mcnemar.test",group=id,test.args=sport~list(correct=FALSE))
print(t_trans); print(t_bin)

# Q09. Revenir à l'enquête principale : construire un tableau de sport selon sexe dans chaque niveau d'études avec tbl_strata. Contrôler les N par strate.
t_strat <- tbl_strata(d,strata=niveau,.tbl_fun=~tbl_summary(.x,by=sexe,include=c(sport,heures),
 type=heures~"continuous",statistic=heures~"{mean} ({sd})") |> add_p(test=list(heures~"t.test",sport~"chisq.test.no.correct")))
print(t_strat); print(table(d$niveau,d$sexe))
# Les p-values par strate sont descriptives/exploratoires ; leur comparaison ne teste pas une interaction.

# Q10. Exporter les résultats, puis expliquer la distinction entre stratification, appariement et pondération. Identifier l'unité correcte pour chaque analyse.
export_html(t_pair_p,out,"avant_apres"); export_html(t_ch,out,"changement"); export_html(t_trans,out,"transitions")
export_html(t_bin,out,"mcnemar"); export_html(t_strat,out,"strates")
# Stratifier = décrire séparément des sous-groupes ; apparier = relier des observations d'une même unité ; pondérer = modifier leur poids analytique.
