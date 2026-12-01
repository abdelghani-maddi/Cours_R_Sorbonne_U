# Série 02 — Jour 01
# Reprendre une enquête et préparer une analyse
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h
# Exécuter depuis la racine du projet RStudio.
# Script corrigé correspondant à travaux/j01_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Le travail porte sur l'extrait Histoire de vie 2003. On s'intéresse aux pratiques de loisirs et à leurs relations avec les caractéristiques sociales. Avant toute analyse, fixer l'unité d'observation, l'événement, les dénominateurs et l'échantillon.
# Les raccourcis RStudio : Ctrl+Entrée pour une ligne, Ctrl+Maj+Entrée pour exécuter le document avec affichage, Ctrl+Maj+F10 pour redémarrer R (Cmd à la place de Ctrl selon le système ; vérifier Tools > Keyboard Shortcuts Help). Utiliser ?fonction, l'autocomplétion et les sections du script (ligne terminée par ----).

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j01"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Ouvrir l’aide de hdv2003. Afficher les dimensions, les noms et la structure. Quelle est l’unité d’observation ? Quel est le millésime ?
help("hdv2003", package = "questionr")
print(dim(d)); print(names(d)); str(d)
# Une ligne correspond à un individu de l'extrait de l'enquête de 2003.
# Il ne s'agit pas de données actuelles ni de l'intégralité de l'enquête.

# Q02. Vérifier que id est unique et sans NA. Expliquer pourquoi le nombre de lignes seul ne suffit pas.
stopifnot(!anyNA(d$id), !anyDuplicated(d$id))
print(length(unique(d$id)))
# Sans identifiant unique, des lignes répétées pourraient représenter plusieurs mesures d'une personne.

# Q03. Construire un tableau des types et des nombres de valeurs manquantes de sexe, age, nivetud, sport et heures.tv.
vars <- c("sexe", "age", "nivetud", "sport", "heures.tv")
audit <- data.frame(variable = vars, classe = vapply(d[vars], function(x) paste(class(x), collapse = "/"), ""),
                    n_na = colSums(is.na(d[vars])), row.names = NULL)
print(audit)

# Q04. Afficher les modalités de sport et leurs effectifs, NA compris. Identifier précisément ce que mesure cette variable.
print(table(d$sport, useNA = "ifany"))
# Pratique de sport ou activité physique pour le plaisir au cours des 12 derniers mois ;
# ce n'est pas une mesure de fréquence ou d'intensité.

# Q05. Recoder sport en 0/1 (1 = oui). Vérifier le recodage par un tableau croisé, sans transformer les NA en 0.
d$sport01 <- binaire_oui(d$sport)
print(table(d$sport, d$sport01, useNA = "ifany"))
stopifnot(identical(is.na(d$sport), is.na(d$sport01)))

# Q06. Calculer la proportion brute de pratiquants et le nombre d’observations utilisées. Pourquoi le dénominateur est-il important ?
n_obs <- sum(!is.na(d$sport01)); n_oui <- sum(d$sport01, na.rm = TRUE)
p <- n_oui/n_obs
print(c(n = n_obs, oui = n_oui, proportion = p))
stopifnot(isTRUE(all.equal(p, mean(d$sport01, na.rm = TRUE))))

# Q07. Croiser sport et sexe. Calculer les pourcentages au sein de chaque modalité de sexe. Énoncer une comparaison en points de pourcentage.
tab <- table(d$sexe, d$sport01)
print(tab); print(round(100*prop.table(tab, 1), 1))
p_sexe <- prop.table(tab, 1)[, "1"]
print(100 * diff(p_sexe))
cat(names(p_sexe)[2], "moins", names(p_sexe)[1], ":", round(100*diff(p_sexe), 1), "points\n")
# Association brute, pas un effet causal.

# Q08. Comparer les distributions d’âge des personnes qui pratiquent ou non. Exporter un boxplot ; signaler ce que la médiane ne dit pas.
print(tapply(d$age, d$sport01, summary))
sauver_png(file.path(out, "age_sport.png"), boxplot(age ~ sport01, data = d,
  xlab = "Sport (0 = non, 1 = oui)", ylab = "Âge (années)"))
# La médiane ne décrit ni la dispersion ni les chevauchements.

# Q09. Construire un échantillon complet sur sport, âge, sexe, niveau d’études. Quantifier les exclusions et comparer la proportion de sportifs avant/après.
a <- base_logit(d)
print(c(initial = nrow(d), retenu = nrow(a), exclus = nrow(d)-nrow(a),
        p_initial = mean(d$sport01, na.rm = TRUE), p_complets = mean(a$sport01)))
# Une différence faible sur ce seul indicateur ne prouve pas l'absence de biais de sélection.

# Q10. Vérifier les références de sexe et niveau. Changer une référence pour voir l’ordre des modalités et expliquer l’intérêt.
print(levels(a$sexe)); print(levels(a$niveau))
a$niveau <- relevel(a$niveau, ref = tail(levels(a$niveau), 1))
print(levels(a$niveau))
# La première modalité sera la référence avec les contrastes de traitement usuels.

# Q11. Exporter le diagnostic CSV et l’échantillon RDS. Relire le RDS et vérifier qu’il est identique.
write.csv(audit, file.path(out, "diagnostic.csv"), row.names = FALSE)
saveRDS(a, file.path(out, "echantillon.rds"))
stopifnot(identical(a, readRDS(file.path(out, "echantillon.rds"))))

# Q12. Écrire quatre lignes sur la portée des résultats (date, sélection, pondération, causalité). Redémarrer R et exécuter le script.
# L'extrait est celui de 2003 ; ne pas le généraliser à la France actuelle.
# Les cas complets peuvent différer des observations exclues.
# La documentation de l'extrait indique que le poids est fourni à titre pédagogique :
# nous travaillons sans pondération et ne prétendons pas estimer une prévalence nationale.
# Le dispositif transversal ne permet pas une conclusion causale.
print(sessionInfo())
