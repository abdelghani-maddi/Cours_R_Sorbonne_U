# SERIE 01 BIS — JOUR 01 — Construire un tableau à partir d'une question sociologique
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 3 h 30. À rendre : fiche de spécification, diagnostic et trois versions du tableau.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j01"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Identifier l'unité, le domaine, la variable de comparaison et les variables à décrire. Vérifier la clé et les niveaux.
stopifnot(nrow(d)==720, !anyDuplicated(d$id), !anyNA(d$id))
print(table(d$sexe)); str(d)
# Population fictive de répondants adultes ; comparaison descriptive entre groupes, pas une causalité.

# Q02. Créer un dictionnaire avec type statistique, unité, événement, dénominateur et choix de résumé. Distinguer stockage R et sens statistique.
dict <- tibble(variable=c("age","heures","depenses","niveau","sport"),
 type=c(rep("quantitative",3),"ordinale","binaire"),
 unite=c("ans","h/semaine","€/mois","modalités","1=oui"),
 resume=c("moyenne (ET)","moyenne (ET)","médiane [Q1 ; Q3]","n/N (%)","n/N (%)"))
print(dict); write.csv(dict,file.path(out,"dictionnaire.csv"),row.names=FALSE)

# Q03. Établir les distributions et les manquants par sexe avant de choisir moyenne ou médiane. Contrôler les asymétries.
audit <- d |> group_by(sexe) |> summarise(n=n(), n_heures=sum(!is.na(heures)),
 mean_h=mean(heures,na.rm=TRUE), med_h=median(heures,na.rm=TRUE),
 mean_e=mean(depenses,na.rm=TRUE), med_e=median(depenses,na.rm=TRUE), .groups="drop")
print(audit)
# La médiane est moins sensible aux grandes valeurs de dépenses. L'ET et l'IC n'ont pas la même fonction.

# Q04. Construire le tableau par défaut, inspecter table_body et show_header_names(). Repérer une décision automatique qui mérite d'être imposée explicitement.
t0 <- tbl_summary(d,by=sexe,include=c(age,heures,depenses,niveau,sport))
show_header_names(t0)
print(t0$table_body)
# Les variables 0/1 sont en général dichotomiques ; vérifier la modalité affichée.

# Q05. Construire un tableau avec type, value, statistic, digits, label et include explicitement définis. Faire apparaître n/N plutôt que seulement n.
t1 <- table_profil(d)
print(t1)
print(t1$table_body |> select(any_of(c("variable","row_type","label","stat_0","stat_1","stat_2"))))

# Q06. Comparer continuous et continuous2 pour heures et dépenses. Afficher n disponible, moyenne/ET, médiane/quartiles et étendue avec des unités.
t2 <- tbl_summary(d,by=sexe,include=c(heures,depenses),type=everything()~"continuous2",
 statistic=everything()~c("{N_nonmiss}","{mean} ({sd})","{median} [{p25} ; {p75}]","{min} ; {max}"),
 digits=everything()~1,missing="no") |> add_stat_label()
print(t2)

# Q07. Construire un tableau de statistiques en colonnes avec tbl_wide_summary : moyenne, ET, médiane, P10, P90. Vérifier un percentile avec quantile(type=2).
twide <- tbl_wide_summary(d,include=c(age,heures,depenses),type=everything()~"continuous",
 statistic=c("{mean}","{sd}","{median}","{p10}","{p90}"),digits=everything()~1)
print(twide); print(quantile(d$depenses,c(.1,.9),na.rm=TRUE,type=2))

# Q08. Comparer n de l'en-tête, add_n() et dénominateurs par groupe pour sport. Calculer manuellement deux cellules.
controle <- d |> group_by(sexe) |> summarise(N=n(),n_valide=sum(!is.na(sport)),
 n_oui=sum(sport==1,na.rm=TRUE),p=100*n_oui/n_valide,.groups="drop")
print(controle); stopifnot(sum(controle$n_valide)==sum(!is.na(d$sport)))

# Q09. Extraire une statistique pour le texte avec inline_text() et contrôler la moyenne globale pondérée par les effectifs valides des groupes.
txt <- inline_text(t1,variable=heures,column="stat_0")
print(txt)
m <- weighted.mean(audit$mean_h,audit$n_heures)
stopifnot(isTRUE(all.equal(m,mean(d$heures,na.rm=TRUE))))
# Ne pas moyenner les moyennes sans tenir compte des effectifs valides.

# Q10. Exporter les trois représentations, conserver les objets RDS et rédiger trois phrases interprétables sans regarder le script.
export_html(t1,out,"profil"); export_html(t2,out,"multiligne"); export_html(twide,out,"statistiques_larges")
saveRDS(t1,file.path(out,"profil.rds")); print(audit)
# Préciser population simulée, unités, dénominateurs et distribution des dépenses.
