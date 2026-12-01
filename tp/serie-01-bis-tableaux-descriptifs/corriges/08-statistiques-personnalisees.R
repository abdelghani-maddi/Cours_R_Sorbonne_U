# SERIE 01 BIS — JOUR 08 — Statistiques personnalisées et architecture de tableaux
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : indicateurs sur mesure, tableaux combinés et réutilisables.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j08"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau tbl_continuous des dépenses selon le niveau et la situation, en colonnes selon sexe. Lire la structure lignes/colonnes.
t_cont <- tbl_continuous(d,variable=depenses,include=c(niveau,statut),by=sexe,
 statistic=everything()~"{median} [{p25} ; {p75}]",digits=everything()~1)
print(t_cont)
# Les lignes sont les modalités des facteurs ; les cellules décrivent une variable quantitative.

# Q02. Retrouver la médiane des dépenses dans une cellule à l'aide de filter() et median(). Contrôler les n disponibles.
a <- d |> filter(niveau==levels(niveau)[1],sexe==levels(sexe)[1])
print(c(n=nrow(a),n_val=sum(!is.na(a$depenses)),median=median(a$depenses,na.rm=TRUE)))

# Q03. Ajouter une statistique personnalisée de dispersion robuste aux tableaux de mesures : l'écart interquartile. Comparer à IQR(type=2).
iqr2 <- function(data,variable,...) tibble(iqr=IQR(data[[variable]],na.rm=TRUE,type=2))
t_iqr <- tbl_summary(d,include=c(heures,depenses),type=everything()~"continuous",
 statistic=everything()~"{median} [{p25} ; {p75}]") |>
 add_stat(fns=everything()~iqr2) |> modify_header(iqr="**Q3 − Q1**") |> modify_fmt_fun(iqr~label_style_number(digits=1))
print(t_iqr); print(IQR(d$depenses,na.rm=TRUE,type=2))

# Q04. Écrire une fonction retournant le pourcentage au-dessus d'un seuil de 50 €/mois, sur cas valides, avec tbl_custom_summary. Indiquer que le seuil est pédagogique.
pct50 <- function(data,variable,...) {
 x <- data[[variable]]
 tibble(n_sup=sum(x>50,na.rm=TRUE),n_val=sum(!is.na(x)),pct=100*mean(x>50,na.rm=TRUE))
}
t_custom <- tbl_custom_summary(d,by=sexe,include=depenses,type=depenses~"continuous",
 stat_fns=depenses~pct50,statistic=depenses~"{n_sup}/{n_val} ({pct}%)",
 digits=depenses~c(0,0,1),label=depenses~"Dépenses > 50 €/mois") |>
 modify_footnote_header(all_stat_cols()~"Effectif supérieur au seuil / n valide (%). Seuil fictif")
print(t_custom); print(tapply(d$depenses>50,d$sexe,mean,na.rm=TRUE))
# tbl_custom_summary est une API évolutive ; consulter son aide. Un add_p() automatique pourrait tester les dépenses, pas le franchissement du seuil.

# Q05. Comparer deux fonctions de résumé sur les mêmes variables en juxtaposant moyenne/ET et médiane/quartiles avec tbl_merge().
t_m <- tbl_summary(d,include=c(heures,depenses),type=everything()~"continuous",statistic=everything()~"{mean} ({sd})")
t_q <- tbl_summary(d,include=c(heures,depenses),type=everything()~"continuous",statistic=everything()~"{median} [{p25} ; {p75}]")
t_merge <- tbl_merge(list(t_m,t_q),tab_spanner=c("**Moment**","**Quantiles**")); print(t_merge)
# Chaque table doit décrire les mêmes variables et la même population.

# Q06. Empiler deux blocs thématiques avec tbl_stack(). Définir les titres de sections et conserver des statistiques cohérentes.
t_social <- tbl_summary(d,by=sexe,include=c(age,niveau,statut),type=age~"continuous")
t_loisirs <- tbl_summary(d,by=sexe,include=c(sport,culture,heures,depenses),type=c(heures,depenses)~"continuous")
t_stack <- tbl_stack(list(t_social,t_loisirs),group_header=c("Caractéristiques sociales","Pratiques et dépenses"))
print(t_stack)

# Q07. Construire une table par zone, avec tbl_strata(), puis ajouter un titre de strate qui indique son N. Contrôler les effectifs.
t_strates <- tbl_strata(d,strata=zone,
 .tbl_fun=~tbl_summary(.x,by=sexe,include=c(sport,heures),type=heures~"continuous"),
 .header="**{strata}** (N = {n})")
print(t_strates); print(table(d$zone))
# Les niveaux de sexe et les types doivent rester cohérents d'une strate à l'autre.

# Q08. Construire une fonction réutilisable qui accepte une variable de comparaison avec {{ by }}. Tester sur sexe et zone.
tab_loisirs <- function(data,by) {
 tbl_summary(data,by={{by}},include=c(sport,culture,heures),type=heures~"continuous",
 statistic=list(heures~"{mean} ({sd})",all_categorical()~"{n}/{N} ({p}%)")) |> add_overall()
}
t_sexe <- tab_loisirs(d,sexe); t_zone <- tab_loisirs(d,zone)
print(t_sexe); print(t_zone)
# L'embracement {{ }} transmet une colonne non citée dans le contexte tidy evaluation.

# Q09. Extraire les objets de présentation et construire séparément un fichier numérique par groupe. Montrer pourquoi as_tibble() ne suffit pas pour une méta-analyse.
pres <- as_tibble(t_sexe)
num <- d |> group_by(sexe) |> summarise(n=n(),n_sport=sum(!is.na(sport)),p_sport=mean(sport,na.rm=TRUE),
 heures_moy=mean(heures,na.rm=TRUE),heures_et=sd(heures,na.rm=TRUE),.groups="drop")
str(pres); str(num)
# Les cellules formatées contiennent souvent plusieurs statistiques concaténées ; les données numériques restent distinctes.

# Q10. Exporter les tableaux et le fichier numérique. Rédiger un guide court de choix entre tbl_summary, tbl_continuous, tbl_custom_summary, merge, stack et strata.
export_html(t_cont,out,"continu"); export_html(t_custom,out,"sur_mesure"); export_html(t_iqr,out,"iqr")
export_html(t_merge,out,"juxtapose"); export_html(t_stack,out,"empile"); export_html(t_strates,out,"stratifie")
write.csv(num,file.path(out,"stats_numeriques.csv"),row.names=FALSE)
