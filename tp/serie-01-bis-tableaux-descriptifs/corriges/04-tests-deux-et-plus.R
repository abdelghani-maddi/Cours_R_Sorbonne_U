# SERIE 01 BIS — JOUR 04 — Choisir un test de comparaison : deux groupes ou plus
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableau à tests explicites, diagnostic des distributions et comparaisons post-hoc.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j04"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Préparer un tableau de description selon sexe, sans test. Décrire les effectifs disponibles, la distribution et l'asymétrie des heures et des dépenses.
t0 <- table_profil(d)
print(t0)
print(d |> group_by(sexe) |> summarise(n_h=sum(!is.na(heures)),moy=mean(heures,na.rm=TRUE),et=sd(heures,na.rm=TRUE),
 n_e=sum(!is.na(depenses)),med=median(depenses,na.rm=TRUE),.groups="drop"))
# La distribution des dépenses est asymétrique par construction ; les choix dépendent aussi de l'hypothèse scientifique.

# Q02. Construire un tableau à deux groupes et examiner les tests automatiques de add_p(). Pourquoi préférer les choisir explicitement ?
t_auto <- tbl_summary(d,by=sexe,include=c(heures,depenses,sport,niveau),type=c(heures,depenses)~"continuous") |> add_p()
print(t_auto)
# Les valeurs par défaut dépendent des types et du nombre de groupes ; elles ne sont pas un protocole scientifique.

# Q03. Forcer Welch pour heures, Wilcoxon pour dépenses, khi-deux sans correction pour sport et niveau. Afficher les notes et les p-values non arrondies.
t_test <- tbl_summary(d,by=sexe,include=c(heures,depenses,sport,niveau),type=c(heures,depenses)~"continuous",
 statistic=list(heures~"{mean} ({sd})",depenses~"{median} [{p25} ; {p75}]")) |>
 add_p(test=list(heures~"t.test",depenses~"wilcox.test",c(sport,niveau)~"chisq.test.no.correct"),
 test.args=depenses~list(exact=FALSE),pvalue_fun=label_style_pvalue(digits=3))
print(t_test); print(t_test$table_body |> select(variable,row_type,p.value))

# Q04. Comparer les p-values avec t.test(), wilcox.test() et chisq.test() directement. Vérifier deux concordances numériques.
w <- t.test(heures~sexe,d); r <- wilcox.test(depenses~sexe,d,exact=FALSE)
chi <- chisq.test(table(d$sport,d$sexe),correct=FALSE)
print(c(Welch=w$p.value,Wilcoxon=r$p.value,khi2=chi$p.value))
stopifnot(isTRUE(all.equal(p_brute(t_test,"heures"),w$p.value)),isTRUE(all.equal(p_brute(t_test,"depenses"),r$p.value)))
# Wilcoxon compare les rangs/distributions ; une différence de médianes n'est qu'une interprétation sous hypothèses supplémentaires.

# Q05. Comparer Welch à Student avec var.equal=TRUE. Vérifier les variances, mais ne pas choisir a posteriori le test donnant le plus petit p.
student <- t.test(heures~sexe,d,var.equal=TRUE)
print(tapply(d$heures,d$sexe,var,na.rm=TRUE)); print(c(Welch=w$p.value,Student=student$p.value))
# Welch ne suppose pas des variances égales ; aucune garantie de validité en cas de dépendance entre observations.

# Q06. Comparer les heures entre trois niveaux d'études. Estimer ANOVA classique, ANOVA de Welch et Kruskal-Wallis, en distinguant leurs hypothèses.
print(summary(aov(heures~niveau,d)))
ow <- oneway.test(heures~niveau,d,var.equal=FALSE); kw <- kruskal.test(heures~niveau,d)
print(ow); print(kw)
# L'ANOVA de Welch teste l'égalité des moyennes ; Kruskal-Wallis teste les distributions de rangs.

# Q07. Construire un tableau multigroupe avec add_p(test=...). Pourquoi un p global ne dit-il pas quelles paires diffèrent ?
t3 <- tbl_summary(d,by=niveau,include=c(heures,depenses,sport),type=c(heures,depenses)~"continuous",
 statistic=list(heures~"{mean} ({sd})",depenses~"{median} [{p25} ; {p75}]")) |>
 add_p(test=list(heures~"oneway.test",depenses~"kruskal.test",sport~"chisq.test.no.correct"))
print(t3); stopifnot(isTRUE(all.equal(p_brute(t3,"heures"),ow$p.value)))

# Q08. Effectuer des comparaisons post-hoc par paires : t-tests de Welch et Wilcoxon avec Holm. Identifier les trois paires et la famille corrigée.
print(pairwise.t.test(d$heures,d$niveau,pool.sd=FALSE,p.adjust.method="holm"))
print(pairwise.wilcox.test(d$depenses,d$niveau,p.adjust.method="holm",exact=FALSE))
# Trois paires pour trois groupes ; le choix des comparaisons et de la famille doit être motivé.

# Q09. Calculer les écarts de moyennes par paire et leurs IC95 % non simultanés. Ne pas les confondre avec des IC ajustés pour multiplicité.
pairs <- combn(levels(d$niveau),2,simplify=FALSE)
est <- bind_rows(lapply(pairs,function(g){
 a <- d |> filter(niveau %in% g) |> mutate(niveau=factor(niveau,levels=g))
 tt <- t.test(heures~niveau,a)
 tibble(g1=g[1],g2=g[2],diff=unname(diff(rev(tt$estimate))),bas=tt$conf.int[1],haut=tt$conf.int[2],p=tt$p.value)
}))
est$p_holm <- p.adjust(est$p,"holm"); print(est)
# IC individuels à 95 %, valeurs-p de Holm pour la famille des trois comparaisons.

# Q10. Exporter les tableaux et les contrastes. Rédiger une interprétation qui sépare choix du test, résultat global, comparaison par paire et ampleur.
export_html(t_test,out,"deux_groupes"); export_html(t3,out,"trois_groupes")
write.csv(est,file.path(out,"posthoc.csv"),row.names=FALSE)
# Le résultat n'est pas causal ; les données sont simulées, et les IC ne sont pas des bandes simultanées.
