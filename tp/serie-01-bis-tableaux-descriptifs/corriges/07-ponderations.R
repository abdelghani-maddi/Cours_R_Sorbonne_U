# SERIE 01 BIS — JOUR 07 — Enquêtes pondérées et plans de sondage
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : comparaison non pondérée/pondérée, estimation et IC de sondage.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j07"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Documenter le plan fictif : strates, grappes et poids. Vérifier le nombre de grappes par strate, les poids positifs et leur somme.
print(table(d$strate)); print(d |> distinct(strate,grappe) |> count(strate))
print(summary(d$poids)); print(sum(d$poids)); stopifnot(all(d$poids>0),all(!is.na(d$poids)))
# Le poids est un poids fictif d'expansion. Ce ne sont ni des personnes supplémentaires ni des données représentatives de la France.

# Q02. Calculer la proportion de sportifs non pondérée, puis la proportion pondérée parmi les réponses valides. Écrire la formule.
ok <- !is.na(d$sport)
p0 <- mean(d$sport[ok]); pw <- sum(d$poids[ok]*d$sport[ok])/sum(d$poids[ok])
print(c(non_pondere=p0,pondere=pw,n_valide=sum(ok),N_pondere=sum(d$poids[ok])))
# Numérateur = somme des poids des sportifs ; dénominateur = somme des poids des répondants valides.

# Q03. Créer un objet de sondage avec survey::svydesign, ids, strata et weights. Vérifier la concordance de svymean() avec le calcul précédent.
plan <- survey::svydesign(ids=~grappe,strata=~strate,weights=~poids,data=d,nest=TRUE)
est <- survey::svymean(~sport,plan,na.rm=TRUE)
print(est); print(confint(est))
stopifnot(abs(unname(coef(est))-pw)<1e-10)
# Les IC tiennent compte de la structure du plan renseigné.

# Q04. Comparer à un plan qui utilise les mêmes poids mais ignore les grappes et strates. Distinguer estimation ponctuelle et erreur standard.
plan_simple <- survey::svydesign(ids=~1,weights=~poids,data=d)
e2 <- survey::svymean(~sport,plan_simple,na.rm=TRUE)
print(c(p_plan=coef(est),p_simple=coef(e2),se_plan=survey::SE(est),se_simple=survey::SE(e2)))
# Même estimation pondérée ; l'erreur standard dépend du plan.

# Q05. Construire tbl_svysummary() avec les pourcentages pondérés et les effectifs observés. Afficher les N non pondérés dans les en-têtes.
t_pond <- tbl_svysummary(plan,by=sexe,include=c(age,heures,sport,culture,niveau),
 type=c(age,heures)~"continuous",statistic=list(all_continuous()~"{mean} ({sd})",
 all_categorical()~"{n_unweighted} ({p}%)"),
 digits=list(all_continuous()~1,all_categorical()~c(0,1)),missing_text="Non renseigné") |>
 modify_header(all_stat_cols()~"**{level}**  \n n observé = {n_unweighted}") |>
 modify_footnote_header(all_stat_cols()~"Moyenne (ET) pondérée ; n observé et % pondéré")
print(t_pond)
# Un n observé et un % pondéré ne se recalculent pas l'un à partir de l'autre.

# Q06. Comparer aux statistiques non pondérées en colonnes adjacentes avec tbl_merge(). Documenter la nature des effectifs.
t_non <- tbl_summary(d,by=sexe,include=c(age,heures,sport,culture,niveau),type=c(age,heures)~"continuous",
 statistic=list(all_continuous()~"{mean} ({sd})",all_categorical()~"{n} ({p}%)"))
t_comp <- tbl_merge(list(t_non,t_pond),tab_spanner=c("**Non pondéré**","**Pondéré**"))
print(t_comp)

# Q07. Ajouter des tests de sondage : t-test adapté au plan et khi-deux ajusté de Rao-Scott. Vérifier le test pour le sport.
t_test <- t_pond |> add_p(test=list(all_continuous()~"svy.t.test",all_categorical()~"svy.chisq.test"))
print(t_test)
print(survey::svychisq(~sport+sexe,plan,statistic="F"))
# Ne pas répliquer des observations à l'aide de poids pour appliquer un khi-deux ordinaire.

# Q08. Construire un tableau global pondéré avec intervalles de confiance. Retrouver la moyenne des heures par svymean().
t_ic <- tbl_svysummary(plan,include=c(heures,sport),type=heures~"continuous",
 statistic=list(heures~"{mean} ({sd})",sport~"{p}%")) |> add_ci()
print(t_ic); print(confint(survey::svymean(~heures,plan,na.rm=TRUE)))
# L'ET de la distribution n'est pas l'erreur standard de l'estimation pondérée.

# Q09. Estimer le sport dans le domaine des 18–39 ans avec subset() sur l'objet de sondage, plutôt que reconstruire naïvement le plan.
dom <- subset(plan,groupe=="18–39 ans")
e_dom <- survey::svymean(~sport,dom,na.rm=TRUE); print(e_dom); print(confint(e_dom))
print(c(n=sum(d$groupe=="18–39 ans"),N_pondere=sum(d$poids[d$groupe=="18–39 ans"])))
# L'analyse d'un domaine conserve l'information de plan nécessaire au calcul de la variance.

# Q10. Exporter les tableaux et les estimations. Rédiger une notice sur la signification des poids, les manquants et le plan de sondage.
export_html(t_comp,out,"comparaison"); export_html(t_test,out,"tests_ponderes"); export_html(t_ic,out,"ic_ponderes")
write.csv(data.frame(estimation=c(coef(est),coef(e2),coef(e_dom)),se=c(survey::SE(est),survey::SE(e2),survey::SE(e_dom)),
 methode=c("Plan complet","Poids seuls","Domaine 18–39")),file.path(out,"estimations.csv"),row.names=FALSE)
# Les poids sont simulés ; aucune extrapolation à une population réelle.
