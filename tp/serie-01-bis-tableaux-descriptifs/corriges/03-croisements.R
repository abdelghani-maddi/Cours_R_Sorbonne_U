# SERIE 01 BIS — JOUR 03 — Tableaux croisés : structure, association et diagnostics
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tables croisées avec marges, profils, résidus et un diagnostic de confusion.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j03"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau 3×2 niveau × sport sur cas complets. Vérifier effectifs, marges et nombre d'exclusions.
a <- d |> filter(!is.na(sport)) |> mutate(sport=factor(sport,levels=0:1,labels=c("Non","Oui")))
tab <- table(a$niveau,a$sport); print(addmargins(tab)); stopifnot(sum(tab)==nrow(a))

# Q02. Produire tbl_cross() en effectifs, puis en pourcentages ligne, colonne et cellule. Associer chaque version à une question différente.
ts <- lapply(c("none","row","column","cell"),function(p) tbl_cross(a,row=niveau,col=sport,percent=p))
names(ts)<-c("effectifs","ligne","colonne","cellule")
for(t in ts) print(t)
# Ligne : pratique dans chaque niveau ; colonne : niveau parmi les pratiquants/non ; cellule : part conjointe.

# Q03. Calculer les trois pourcentages directement ; contrôler que les sommes sont égales à 100 au bon endroit.
pr <- prop.table(tab,1); pc <- prop.table(tab,2); pt <- prop.table(tab)
print(round(100*pr,1)); print(round(100*pc,1)); print(round(100*pt,1))
stopifnot(all(abs(rowSums(pr)-1)<1e-10),all(abs(colSums(pc)-1)<1e-10),abs(sum(pt)-1)<1e-10)

# Q04. Choisir la marge utile et supprimer les marges si nécessaire. Construire le tableau transposé pour répondre à la question inverse.
t_no <- tbl_cross(a,row=niveau,col=sport,percent="row",margin=NULL)
t_inv <- tbl_cross(a,row=sport,col=niveau,percent="row")
print(t_no); print(t_inv)

# Q05. Ajouter un test global d'indépendance du khi-deux. Vérifier les effectifs attendus, la statistique, les ddl et la valeur-p avec R.
tt <- chisq.test(tab,correct=FALSE)
print(tt); print(round(tt$expected,1))
t_p <- tbl_cross(a,row=niveau,col=sport,percent="row") |> add_p(test="chisq.test.no.correct")
print(t_p)
# Le test porte sur l'ensemble du tableau, pas sur une cellule isolée.

# Q06. Calculer les résidus de Pearson et les résidus standardisés. Repérer les cellules qui s'écartent de l'indépendance.
print(round(tt$residuals,2)); print(round(tt$stdres,2))
# Résidu positif : surreprésentation relativement à l'indépendance.
# Les résidus ne sont pas des tests indépendants ; ne pas multiplier les tests sans correction.

# Q07. Calculer le V de Cramér, ajouter cette mesure au diagnostic et expliquer pourquoi un petit p ne donne pas une taille d'association.
v <- cramer_v(tab); print(v); stopifnot(v>=0,v<=1)
# V mesure l'intensité globale non directionnelle. Pas de seuil universel fort/faible.

# Q08. Créer un petit tableau rare fictif et comparer Fisher et khi-deux. Examiner les attendus avant de choisir.
rare <- matrix(c(1,9,7,3),nrow=2,byrow=TRUE)
print(suppressWarnings(chisq.test(rare,correct=FALSE))$expected)
print(fisher.test(rare)); print(suppressWarnings(chisq.test(rare,correct=FALSE)))
# Fisher conditionne sur les marges ; son test exact n'est pas le test asymptotique.

# Q09. Étudier l'association niveau × sport séparément par classe d'âge avec tbl_strata. Contrôler les différences de composition.
strates <- tbl_strata(a,strata=groupe,.tbl_fun=~tbl_cross(.x,row=niveau,col=sport,percent="row",margin=NULL))
print(strates); print(round(prop.table(table(a$niveau,a$groupe),1),2))
# Le tableau stratifié décrit des associations conditionnelles ; il ne constitue pas un ajustement causal.

# Q10. Exporter les quatre versions, le test global et les profils/résidus numériques. Rédiger une conclusion avec dénominateur, ampleur et prudence.
for(nm in names(ts)) export_html(ts[[nm]],out,nm)
export_html(t_p,out,"test_global"); export_html(strates,out,"strates")
write.csv(as.data.frame(as.table(tt$stdres)),file.path(out,"residus_standardises.csv"),row.names=FALSE)
print(c(N=sum(tab),V=v,p=tt$p.value))
