# SERIE 01 BIS — JOUR 10 — Dossier appliqué : pratiques sportives et différenciations sociales
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 5 h. À rendre : dossier reproductible, tableaux prêts à publier et note de 500–700 mots.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j10"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Charger le vrai jeu de données hdv2003 de questionr, dans un environnement local. Documenter la source, le millésime et l'unité d'observation.
e <- new.env(); utils::data("hdv2003",package="questionr",envir=e)
a <- as_tibble(e$hdv2003)
stopifnot(nrow(a)==2000,!anyDuplicated(a$id))
print(names(a)); print(table(a$sport,useNA="ifany")); print(table(a$sexe,useNA="ifany"))
# Extrait pédagogique de l'enquête Histoire de vie 2003 de l'Insee, pas un échantillon représentatif de la France actuelle.

# Q02. Formuler une question descriptive : comment la pratique sportive varie-t-elle selon sexe, âge et niveau d'études ? Créer une variable binaire explicite et des classes d'âge justifiées.
z <- tolower(trimws(as.character(a$sport)))
stopifnot(all(is.na(z)|z %in% c("oui","non")))
a <- a |> mutate(sport01=as.integer(z=="oui"),age_cat=cut(age,breaks=c(-Inf,40,60,Inf),right=FALSE,
 labels=c("Moins de 40 ans","40–59 ans","60 ans et plus")),sexe=factor(sexe),niveau=factor(nivetud))
print(table(a$sport,a$sport01,useNA="ifany")); print(table(a$age_cat,useNA="ifany"))
# Les classes sont fixées avant inspection de la significativité ; sport est un événement, pas une fréquence.

# Q03. Établir le bilan des manquants, distinguer la population de chaque tableau et ne pas utiliser les poids pédagogiques comme des poids d'enquête validés.
vars <- c("sport01","sexe","age","age_cat","niveau","heures.tv")
audit <- tibble(variable=vars,n_total=nrow(a),n_valide=colSums(!is.na(a[vars])),n_manquant=colSums(is.na(a[vars])))
print(audit); write.csv(audit,file.path(out,"audit.csv"),row.names=FALSE)
# L'analyse est non pondérée ; la portée est l'extrait et non la population nationale.

# Q04. Produire le tableau 1 des caractéristiques selon pratique sportive, avec total, n valides, libellés, statistiques et dénominateurs adaptés.
b <- a |> filter(!is.na(sport01)) |> mutate(pratique=factor(sport01,levels=0:1,labels=c("Non","Oui")))
t1 <- tbl_summary(b,by=pratique,include=c(age,sexe,niveau,heures.tv),type=c(age,heures.tv)~"continuous",
 label=list(age~"Âge (années)",sexe~"Sexe",niveau~"Niveau d'études",heures.tv~"Télévision (h/jour)"),
 statistic=list(age~"{mean} ({sd})",heures.tv~"{median} [{p25} ; {p75}]",all_categorical()~"{n}/{N} ({p}%)"),
 missing_text="Non renseigné") |> add_overall() |> add_n()
print(t1)

# Q05. Ajouter les tests de comparaison adaptés, définir la famille de tests et corriger Holm. Vérifier les p-values sur des données non arrondies.
t1p <- t1 |> add_p(test=list(age~"t.test",heures.tv~"wilcox.test",all_categorical()~"chisq.test.no.correct"),
 test.args=heures.tv~list(exact=FALSE)) |> add_q(method="holm")
print(t1p)
print(t1p$table_body |> filter(!is.na(p.value)) |> select(variable,p.value,q.value))
# Les tests supposent ici des observations indépendantes ; l'extrait pédagogique ne justifie pas une inférence nationale.

# Q06. Produire le tableau 2 : proportions de pratique selon niveau d'études avec % en ligne, test global, effectifs attendus et V de Cramér.
c <- b |> filter(!is.na(niveau)) |> mutate(niveau=droplevels(niveau))
ct <- table(c$niveau,c$pratique); chi <- chisq.test(ct,correct=FALSE)
print(chi$expected)
t2 <- tbl_cross(c,row=niveau,col=pratique,percent="row") |> add_p(test="chisq.test.no.correct")
print(t2); print(cramer_v(ct))
# Si des cellules sont rares, considérer le test exact ou une variante justifiée ; ne pas recoder pour obtenir un p faible.

# Q07. Produire le tableau 3 : sport par sexe et classe d'âge. Calculer l'écart de proportions global femmes-hommes dans le sens documenté.
cc <- b |> filter(!is.na(sexe),!is.na(age_cat)) |> mutate(sexe=droplevels(sexe))
t3 <- tbl_strata(cc,strata=age_cat,.tbl_fun=~tbl_summary(.x,by=sexe,include=sport01,
 type=sport01~"dichotomous",value=sport01~1,statistic=sport01~"{n}/{N} ({p}%)"))
print(t3)
print(tapply(cc$sport01,cc$sexe,mean)); print(levels(cc$sexe))
# Éviter une comparaison de p-values par strate ; une interaction sera étudiée dans la série 02.

# Q08. Construire un tableau distinct de différences et IC pour deux groupes de sexe. Vérifier l'événement et la première référence ; contrôler la différence directement.
t4 <- tbl_summary(cc,by=sexe,include=sport01,type=sport01~"dichotomous",value=sport01~1,
 statistic=sport01~"{n}/{N} ({p}%)") |> add_difference(test=sport01~"prop.test",
 test.args=sport01~list(correct=FALSE))
p <- tapply(cc$sport01,cc$sexe,mean)
print(t4); print(c(ecart_points=100*(p[1]-p[2]))); print(names(p))
# Indiquer le sens exact de la soustraction ; ne pas confondre points de % et rapport de proportions.

# Q09. Mettre en forme les quatre tableaux, exporter en HTML et Word, et produire un fichier numérique des effectifs par sexe et âge. Comparer une cellule à la source.
t1f <- t1p |> bold_labels() |> modify_caption("**Tableau 1. Profil selon la pratique sportive**") |>
 modify_source_note("Insee, Histoire de vie 2003, extrait questionr ; analyses non pondérées.")
t2f <- t2 |> bold_labels() |> modify_caption("**Tableau 2. Pratique selon le niveau d'études**")
for (i in seq_along(list(t1f,t2f,t3,t4))) export_html(list(t1f,t2f,t3,t4)[[i]],out,paste0("tableau_",i))
flextable::save_as_docx("Profil"=as_flex_table(t1f),"Niveau"=as_flex_table(t2f),
 "Strates d'âge"=as_flex_table(t3),"Différences"=as_flex_table(t4),path=file.path(out,"tableaux.docx"))
num <- cc |> group_by(sexe,age_cat) |> summarise(n=n(),oui=sum(sport01),p=mean(sport01),.groups="drop")
write.csv(num,file.path(out,"numerique.csv"),row.names=FALSE); print(num)

# Q10. Rédiger la note de 500–700 mots : question, données, résultats chiffrés, IC et tests, stratification, limites. Recréer le dossier depuis une session R neuve.
writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
saveRDS(list(profil=t1f,croisement=t2f,strates=t3,differences=t4),file.path(out,"tableaux.rds"))
stopifnot(all(file.exists(file.path(out,c("tableau_1.html","tableau_2.html","tableau_3.html","tableau_4.html","tableaux.docx","audit.csv","numerique.csv")))))
# Note à rédiger par l'étudiant : dénominateurs et manquants, différences absolues et IC,
# association descriptive et non causale, limite du millésime et de l'échantillon ; pas d'inférence nationale.
# Transition : une régression logistique permettra ensuite d'étudier les associations conditionnelles.
