# SERIE 01 BIS — JOUR 05 — Incertitude, différences, tailles d'effet et multiplicité
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableaux d'IC, différences brutes et ajustement de multiplicité.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j05"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau global pour heures, sport et culture. Ajouter un IC de moyenne (t) et des IC de proportions (Wilson).
t_ci <- tbl_summary(d,include=c(heures,sport,culture),type=heures~"continuous",
 statistic=heures~"{mean} ({sd})") |>
 add_ci(method=list(heures~"t.test",c(sport,culture)~"wilson"))
print(t_ci)
# Les IC décrivent l'incertitude d'une estimation, non la dispersion des personnes.

# Q02. Vérifier l'IC de la moyenne des heures à la main. Comparer à t.test() et à la moyenne ± écart-type.
x <- na.omit(d$heures); m <- mean(x); s <- sd(x); se <- s/sqrt(length(x))
ic <- m+c(-1,1)*qt(.975,length(x)-1)*se
print(c(moy=m,ET=s,SE=se,bas=ic[1],haut=ic[2])); print(t.test(x)$conf.int)
stopifnot(max(abs(ic-t.test(x)$conf.int))<1e-10)

# Q03. Vérifier l'IC de Wilson de sport (sans correction de continuité). Expliquer pourquoi l'IC de Wald naïf est fragile près de 0 ou 1.
n <- sum(!is.na(d$sport)); k <- sum(d$sport,na.rm=TRUE)
print(prop.test(k,n,correct=FALSE)$conf.int)
print(prop.test(1,12,correct=FALSE)$conf.int)
p <- 1/12; print(p+c(-1,1)*1.96*sqrt(p*(1-p)/12))
# Le Wald naïf peut dépasser les bornes [0,1].

# Q04. Construire un tableau de différences entre femmes et hommes avec add_difference : Welch pour heures, différence de proportions pour sport/culture. Afficher le sens de soustraction.
t_diff <- tbl_summary(d,by=sexe,include=c(heures,sport,culture),type=heures~"continuous",
 statistic=list(heures~"{mean} ({sd})",all_dichotomous()~"{n}/{N} ({p}%)")) |>
 add_difference(test=list(heures~"t.test",all_dichotomous()~"prop.test"),
 test.args=all_tests("prop.test")~list(correct=FALSE),conf.level=.95) |>
 modify_header(estimate="**Différence : Femmes − Hommes**")
print(t_diff)
# Les différences de proportions sont exprimées en points de pourcentage dans la présentation par défaut.

# Q05. Retrouver les écarts avec des calculs directs. Vérifier le sens de l'estimation dans table_body, sans lire les chaînes arrondies.
h <- tapply(d$heures,d$sexe,mean,na.rm=TRUE); s <- tapply(d$sport,d$sexe,mean,na.rm=TRUE)
print(c(ecart_h=h[1]-h[2],ecart_s=s[1]-s[2],points=100*(s[1]-s[2])))
b <- t_diff$table_body
print(b |> filter(!is.na(estimate)) |> select(variable,estimate,conf.low,conf.high,p.value))
stopifnot(abs(b$estimate[b$variable=="heures" & !is.na(b$estimate)][1]-(h[1]-h[2]))<1e-8)

# Q06. Calculer la différence moyenne standardisée (SMD) des heures avec une variance de référence explicitée. Comparer à add_difference(test='smd').
sdg <- tapply(d$heures,d$sexe,sd,na.rm=TRUE)
smd <- (h[1]-h[2])/sqrt(mean(sdg^2)); print(smd)
t_smd <- tbl_summary(d,by=sexe,include=heures,statistic=heures~"{mean} ({sd})",type=heures~"continuous") |>
 add_difference(test=heures~"smd")
print(t_smd)
# SMD : contraste sans unité ; les conventions de variance et de signe peuvent varier selon les implémentations.

# Q07. Calculer différence de proportions, ratio de proportions et rapport de cotes pour le sport. Comparer les échelles sans les assimiler.
p1 <- unname(s[1]); p2 <- unname(s[2])
print(c(points=100*(p1-p2),ratio_proportions=p1/p2,OR=(p1/(1-p1))/(p2/(1-p2))))
# Un OR ne multiplie pas une probabilité ; les écarts absolus dépendent du niveau initial.

# Q08. Définir une famille de cinq tests sur des indicateurs de loisirs. Ajouter les corrections Holm et BH dans deux tableaux distincts.
t_p <- tbl_summary(d,by=sexe,include=c(heures,depenses,sport,culture,satisfaction),
 type=c(heures,depenses)~"continuous") |>
 add_p(test=list(heures~"t.test",depenses~"wilcox.test",all_categorical()~"chisq.test.no.correct"),
 test.args=depenses~list(exact=FALSE))
t_h <- add_q(t_p,method="holm"); t_bh <- add_q(t_p,method="BH")
print(t_h); print(t_bh)
# Holm contrôle l'erreur familiale ; BH vise le taux attendu de fausses découvertes sous conditions.

# Q09. Vérifier les p ajustées à la main et expliquer pourquoi l'ajustement n'est pas appliqué seulement aux p < 0,05.
b <- t_p$table_body |> filter(!is.na(p.value)) |> select(variable,p.value)
b$q_holm <- p.adjust(b$p.value,"holm"); b$q_BH <- p.adjust(b$p.value,"BH")
print(b)
z <- t_h$table_body |> filter(!is.na(p.value)) |> select(variable,q.value)
stopifnot(isTRUE(all.equal(b$q_holm,z$q.value)))
# La famille est définie par les questions scientifiques, pas après inspection des résultats.

# Q10. Exporter un tableau d'estimations et un tableau de tests corrigés. Rédiger deux conclusions où l'importance substantielle ne se réduit pas au seuil de 5 %.
export_html(t_ci,out,"ic"); export_html(t_diff,out,"differences"); export_html(t_smd,out,"smd")
export_html(t_h,out,"holm"); export_html(t_bh,out,"BH")
write.csv(b,file.path(out,"multiplicite.csv"),row.names=FALSE)
# Un IC large incluant zéro n'établit pas l'absence de différence ; un résultat précis mais minime peut être peu substantiel.
