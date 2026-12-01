# SERIE 01 BIS — JOUR 02 — Dénominateurs, données manquantes et réponses multiples
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : audit, tableau des réponses multiples et tableau Likert.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j02"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Comparer non-réponse à une variable et non-réponse à une question à choix multiples. Vérifier la cohérence des trois indicateurs motifs.
motifs <- c("motif_cout","motif_temps","motif_distance")
print(colSums(is.na(d[motifs])))
stopifnot(all(rowSums(is.na(d[motifs])) %in% c(0,3)))
# Non coché (0) et question non répondue (NA) ne sont pas équivalents.

# Q02. Calculer la part des réponses valides à sport par sexe et âge. Repérer des dénominateurs différents.
valides <- d |> group_by(sexe,groupe) |> summarise(N=n(),n_val=sum(!is.na(sport)),
 taux_reponse=n_val/N,.groups="drop")
print(valides)

# Q03. Présenter les non-réponses comme ligne d'information avec missing_stat. Puis recoder NA en catégorie explicite et comparer les pourcentages.
t_na <- tbl_summary(d,by=sexe,include=sport,type=sport~"categorical",
 missing="always",missing_text="Non renseigné",missing_stat="{N_miss} ({p_miss}%)")
d2 <- d |> mutate(sport_exp=factor(ifelse(is.na(sport),"Non renseigné",ifelse(sport==1,"Oui","Non")),
 levels=c("Non","Oui","Non renseigné")))
t_exp <- tbl_summary(d2,by=sexe,include=sport_exp,type=sport_exp~"categorical")
print(t_na); print(t_exp)
# L'option explicite inclut les non-réponses dans le dénominateur des modalités.

# Q04. Produire la proportion de chaque motif parmi les personnes ayant répondu, sans faire sommer les trois pourcentages à 100 %.
m <- d |> select(all_of(motifs))
t_m <- tbl_summary(m, type=everything()~"dichotomous",
 value=list(motif_cout~1,motif_temps~1,motif_distance~1),statistic=everything()~"{n}/{N} ({p}%)") |> add_n()
print(t_m)
p <- colMeans(m,na.rm=TRUE); print(100*p); print(sum(100*p))
# Les mêmes personnes peuvent citer plusieurs motifs.

# Q05. Calculer la part de chaque motif parmi les citations (mentions) et comparer à la part parmi les personnes.
mentions <- colSums(m,na.rm=TRUE)
print(data.frame(motif=names(mentions),personnes_pct=100*p,mentions_pct=100*mentions/sum(mentions)))
stopifnot(abs(sum(mentions/sum(mentions))-1)<1e-10)

# Q06. Passer les motifs en format long avec id. Vérifier le nombre de personnes et le nombre de lignes, puis reconstruire les dénominateurs.
long <- d |> select(id,sexe,all_of(motifs)) |> pivot_longer(all_of(motifs),names_to="motif",values_to="cite")
stopifnot(nrow(long)==3*nrow(d),n_distinct(long$id)==nrow(d))
print(long |> group_by(sexe,motif) |> summarise(n=sum(cite==1,na.rm=TRUE),N=sum(!is.na(cite)),p=n/N,.groups="drop"))

# Q07. Calculer le nombre de motifs cités par personne (0–3). Préserver NA pour les non-répondants. Comparer à un rowSums naïf.
d$nb_motifs <- ifelse(rowSums(is.na(m))==3,NA_integer_,rowSums(m,na.rm=TRUE))
print(table(d$nb_motifs,useNA="ifany")); print(table(rowSums(m,na.rm=TRUE)))
stopifnot(sum(is.na(d$nb_motifs))==45)

# Q08. Construire tbl_likert() avec deux questions ordinales de mêmes modalités. Afficher les N disponibles et vérifier l'ordre.
t_l <- tbl_likert(d,include=c(satisfaction,acces),
 label=list(satisfaction~"Satisfaction",acces~"Accès aux loisirs"),digits=everything()~c(0,1)) |> add_n()
print(t_l); print(levels(d$satisfaction))
# Ne pas interpréter automatiquement les codes ordinaux comme une échelle d'intervalle.

# Q09. Créer un indicateur satisfait (deux modalités favorables), calculer la proportion et l'IC binomial de Wilson. Dire ce que le regroupement masque.
d$sat01 <- ifelse(is.na(d$satisfaction),NA_integer_,as.integer(d$satisfaction %in% c("Satisfait","Très satisfait")))
t_s <- tbl_summary(d,include=sat01,type=sat01~"dichotomous",value=sat01~1,
 label=sat01~"Satisfait ou très satisfait") |> add_ci(method=sat01~"wilson")
print(t_s)
# La synthèse perd l'intensité et les catégories non favorables.

# Q10. Exporter les tableaux et une table numérique des mentions. Rédiger une note sur non-réponse, choix multiples et échelle ordinale.
export_html(t_na,out,"manquants"); export_html(t_exp,out,"categorie_exp"); export_html(t_m,out,"motifs")
export_html(t_l,out,"likert"); export_html(t_s,out,"satisfaction_ic")
write.csv(data.frame(motif=names(p),part_repondants=p,part_mentions=mentions/sum(mentions)),file.path(out,"motifs.csv"),row.names=FALSE)
