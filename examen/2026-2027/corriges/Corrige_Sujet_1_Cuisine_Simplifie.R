# Master 2 Sociologie - R et RStudio - 2026-2027
# Corrigé du sujet 1 : Pratique de la cuisine
# Exécuter les commandes dans l'ordre avec Ctrl + Entrée dans RStudio.
# Les analyses sont non pondérées, comme demandé dans le sujet.

# Installation uniquement si nécessaire :
# install.packages(c("questionr", "dplyr", "tidyr", "gtsummary"))
library(questionr)
library(dplyr)
library(tidyr)
library(gtsummary)

# 1. EXPLORATION DES DONNÉES (4 points) ------------------------------

# 1.1. Charger les données et découvrir le tableau

data(hdv2003)
df <- hdv2003
dim(df)
names(df)
head(df)
# 2 000 lignes et 20 colonnes. Une ligne = une personne interrogée.
# Une colonne = une information sur cette personne.

# 1.2. Structure et types des variables

str(df)
# age : quantitative discrète (âge en années entières) ; integer.
# heures.tv : quantitative (heures, y compris décimales) ; numeric.
# sexe : qualitative nominale ; factor.
# nivetud : qualitative ordinale ; factor.
# cuisine : qualitative nominale à deux modalités (Non/Oui) ; factor.

# 1.3. Nombre de valeurs manquantes par variable

colSums(is.na(df))
sort(colSums(is.na(df)), decreasing = TRUE)
# Les trois variables les plus concernées sont trav.imp, trav.satisf
# (952 valeurs manquantes chacune) et qualif (347).
# Une valeur manquante (NA) n'est pas égale à zéro.

# 1.4. Modalités et valeurs extrêmes

table(df$nivetud, useNA = "ifany")
table(df$occup, useNA = "ifany")
min(df$heures.tv, na.rm = TRUE)
max(df$heures.tv, na.rm = TRUE)
# 8 modalités pour nivetud, 7 pour occup. La télévision varie de 0 à 12 h.
# Les heures peuvent être décimales ; ne pas les arrondir avant le recodage.
# na.rm = TRUE permet de faire le calcul malgré les NA.

# 2. PRÉPARATION DES DONNÉES (6 points) ------------------------------

# 2.1. Recoder quatre variables avec mutate() et case_when()
# Les variables initiales sont conservées. Sans condition vraie,
# case_when() renvoie NA : on ne remplace donc pas les non-réponses.

df <- df |> mutate(age_cat = case_when(
  age >= 18 & age < 35 ~ "18-34 ans",
  age >= 35 & age < 55 ~ "35-54 ans",
  age >= 55 ~ "55 ans et plus"
))

df <- df |> mutate(tv_cat = case_when(
  heures.tv == 0 ~ "0 heure",
  heures.tv > 0 & heures.tv < 3 ~ "Plus de 0, moins de 3 h",
  heures.tv >= 3 ~ "3 h et plus"
))

df <- df |> mutate(etude_cat = case_when(
  nivetud %in% c("N'a jamais fait d'etudes",
                 "A arrete ses etudes, avant la derniere annee d'etudes primaires",
                 "Derniere annee d'etudes primaires") ~ "Primaire ou moins",
  nivetud %in% c("1er cycle", "2eme cycle",
                 "Enseignement technique ou professionnel court",
                 "Enseignement technique ou professionnel long") ~ "Secondaire",
  nivetud == "Enseignement superieur y compris technique superieur" ~ "Supérieur"
))

df <- df |> mutate(occup_cat = case_when(
  occup %in% c("Exerce une profession", "Chomeur") ~ "Actifs",
  occup %in% c("Etudiant, eleve", "Au foyer") ~ "Études/foyer",
  occup %in% c("Retraite", "Retire des affaires", "Autre inactif") ~ "Retraite/autres inactifs"
))
# %in% permet de regrouper plusieurs modalités dans une même catégorie.
# Les chômeurs font partie de la population active.

# On met les catégories dans l'ordre souhaité pour les tableaux.
df$age_cat <- factor(df$age_cat, levels = c("18-34 ans", "35-54 ans", "55 ans et plus"))
df$tv_cat <- factor(df$tv_cat, levels = c("0 heure", "Plus de 0, moins de 3 h", "3 h et plus"))
df$etude_cat <- factor(df$etude_cat, levels = c("Primaire ou moins", "Secondaire", "Supérieur"))
df$occup_cat <- factor(df$occup_cat)

# 2.2. Vérifier les recodages
# Les tableaux croisés montrent la correspondance ancien/nouveau codage.

table(df$age, df$age_cat, useNA = "ifany")
table(df$heures.tv, df$tv_cat, useNA = "ifany")
table(df$nivetud, df$etude_cat, useNA = "ifany")
table(df$occup, df$occup_cat, useNA = "ifany")

# Distribution des nouvelles variables :
table(df$age_cat, useNA = "ifany")
table(df$tv_cat, useNA = "ifany")
table(df$etude_cat, useNA = "ifany")
table(df$occup_cat, useNA = "ifany")

# Les NA doivent être les mêmes avant et après chaque recodage.
# Chaque résultat doit être égal à 0 (aucun changement de statut NA).
sum(is.na(df$age) != is.na(df$age_cat))
sum(is.na(df$heures.tv) != is.na(df$tv_cat))
sum(is.na(df$nivetud) != is.na(df$etude_cat))
sum(is.na(df$occup) != is.na(df$occup_cat))
# Avant/après : 0 NA pour l'âge, 5 pour la télévision, 112 pour
# le niveau d'études et 0 pour l'occupation.

# 2.3. Sélection des variables et suppression des lignes incomplètes

df2 <- df |> select(cuisine, sexe, age, age_cat, heures.tv,
                    tv_cat, etude_cat, occup_cat, bricol, sport)
avant <- nrow(df2)
df2 <- df2 |> drop_na()
apres <- nrow(df2)

avant
apres
avant - apres
round(100 * (avant - apres) / avant, 1)
colSums(is.na(df2))
# On sélectionne les colonnes AVANT de supprimer les NA : il ne faut pas
# exclure des personnes pour une information qui ne sert pas à l'analyse.
# Le pourcentage d'exclus se calcule sur l'effectif initial (2 000).
# À partir d'ici, les analyses portent uniquement sur df2.

# 3. ANALYSE DESCRIPTIVE UNIVARIÉE (4 points) -----------------------

# 3.1. Tri à plat : effectifs et pourcentages

table(df2$cuisine)
round(100 * prop.table(table(df2$cuisine)), 1)
# Lire la ligne Oui : c'est la proportion de personnes qui font de la cuisine pour le plaisir
# parmi tous les individus retenus dans df2.

# 3.2. Nombre d'heures de télévision par jour

mean(df2$heures.tv)
median(df2$heures.tv)
sd(df2$heures.tv)
quantile(df2$heures.tv)

hist(df2$heures.tv, main = "Temps passé devant la télévision",
     xlab = "Heures par jour", ylab = "Effectifs", col = "lightblue")
# La médiane partage l'échantillon en deux. Les premier et troisième
# quartiles délimitent les 50 % centraux. L'écart-type mesure la dispersion.
# Observer la concentration des valeurs autour de quelques heures et la
# queue vers les valeurs élevées. Une moyenne supérieure à la médiane
# est cohérente avec une asymétrie à droite.

# 3.3. Tableau descriptif global avec gtsummary
# type impose les deux variables quantitatives et affiche toutes les
# modalités des variables qualitatives (y compris les Oui et Non).

df2 |> tbl_summary(
  type = list(c(age, heures.tv) ~ "continuous",
              c(cuisine, sexe, age_cat, tv_cat, etude_cat, occup_cat,
                bricol, sport) ~ "categorical"),
  statistic = list(all_continuous() ~ "{mean} ({sd})",
                   all_categorical() ~ "{n} ({p}%)"),
  missing = "no"
)
# Pour commenter deux caractéristiques, lire par exemple l'âge moyen
# (en années) et la proportion de femmes dans le tableau, puis les citer.
# Les pourcentages portent sur l'ensemble de df2.

# 4. ANALYSE DES RELATIONS ENTRE VARIABLES (6 points) ----------------

# 4.1. Sexe et cuisine : pourcentages en ligne

tab_sexe <- table(df2$sexe, df2$cuisine)
tab_sexe
pct_sexe <- 100 * prop.table(tab_sexe, 1)
round(pct_sexe, 1)

# Écart en points de pourcentage : femmes moins hommes.
round(pct_sexe["Femme", "Oui"] - pct_sexe["Homme", "Oui"], 1)
# Comparer les deux valeurs de la colonne Oui. Un écart positif indique
# une pratique plus fréquente chez les femmes, un écart négatif chez les hommes.
# Le dénominateur est le nombre de femmes ou le nombre d'hommes, séparément.

# 4.2. Classe d'âge et cuisine

tab_age <- table(df2$age_cat, df2$cuisine)
tab_age
pct_age <- 100 * prop.table(tab_age, 1)
round(pct_age, 1)

barplot(pct_age[, "Oui"], main = "Pratique de la cuisine selon l'âge",
        xlab = "Classe d'âge", ylab = "% de Oui", ylim = c(0, 100),
        col = "lightblue")
# Chaque barre est le pourcentage de Oui dans une classe d'âge.
# Comparer les trois hauteurs : repérer la classe où la pratique est
# la plus fréquente et celle où elle est la moins fréquente.

# 4.3. Sexe ET classe d'âge : effectif et pourcentage de Oui
# group_by() forme les six groupes. n() compte toutes les personnes
# d'un groupe et sum(cuisine == "Oui") compte celles qui ont répondu Oui.

groupes <- df2 |> group_by(age_cat, sexe) |> summarise(
  effectif = n(),
  oui = sum(cuisine == "Oui"),
  pourcentage = 100 * oui / effectif,
  .groups = "drop"
)
groupes

# Pour comparer simplement les femmes et les hommes dans chaque classe :
# on reprend les mêmes pourcentages en ligne qu'en 4.1, par classe d'âge.
# (Les effectifs des six groupes sont déjà dans le tableau groupes.)

jeunes <- df2 |> filter(age_cat == "18-34 ans")
p1 <- 100 * prop.table(table(jeunes$sexe, jeunes$cuisine), 1)
round(p1, 1)
round(p1["Femme", "Oui"] - p1["Homme", "Oui"], 1)

adultes <- df2 |> filter(age_cat == "35-54 ans")
p2 <- 100 * prop.table(table(adultes$sexe, adultes$cuisine), 1)
round(p2, 1)
round(p2["Femme", "Oui"] - p2["Homme", "Oui"], 1)

seniors <- df2 |> filter(age_cat == "55 ans et plus")
p3 <- 100 * prop.table(table(seniors$sexe, seniors$cuisine), 1)
round(p3, 1)
round(p3["Femme", "Oui"] - p3["Homme", "Oui"], 1)
# Comparer les trois écarts (toujours femmes moins hommes).
# Même signe : le sens du constat global est conservé dans la classe d'âge.
# Signe opposé : le constat global est inversé dans cette classe.
# La taille de l'écart peut varier même si son sens reste identique.

# 4.4. Tableau descriptif selon la pratique et tests de significativité

df2 |> tbl_summary(
  by = cuisine,
  include = c(sexe, age_cat, tv_cat, etude_cat, occup_cat, bricol, sport),
  type = everything() ~ "categorical",
  statistic = all_categorical() ~ "{n} ({p}%)",
  missing = "no"
) |> add_p()

# a) Lire la colonne p-value du tableau, pour chaque variable :
# p < 0,05 : association statistiquement significative au seuil de 5 %.
# p >= 0,05 : on ne met pas en évidence d'association à ce seuil.
# La p-value ne mesure pas l'importance de la différence et ne prouve
# pas une causalité. Aucun calcul supplémentaire n'est demandé.

# b) Choisir deux variables et commenter les pourcentages du tableau,
# dont au moins une avec p < 0,05. Le tableau compare le profil des
# personnes ayant répondu Oui et celui des personnes ayant répondu Non.
# Exemple de lecture : part des femmes parmi les Oui, et parmi les Non.
# Ce ne sont PAS les pourcentages de Oui parmi les femmes de la question 4.1.
# On retrouve exactement les pourcentages de colonne avec ces commandes :
round(100 * prop.table(table(df2$sexe, df2$cuisine), 2), 1)
round(100 * prop.table(table(df2$age_cat, df2$cuisine), 2), 1)
# Si besoin, choisir une autre variable significative du tableau gtsummary.

# 4.5. Synthèse attendue (5 à 8 lignes)
# Rédiger en s'appuyant sur les sorties des questions 3.1 et 4.1 à 4.4 :
# - Donner le pourcentage total de personnes qui font de la cuisine pour le plaisir.
# - Indiquer quel sexe présente la plus forte proportion et chiffrer l'écart.
# - Indiquer les classes d'âge où la pratique est la plus/moins fréquente.
# - Dire si le sens de l'écart entre les sexes se maintient dans les trois classes.
# - Citer les associations significatives et au moins un résultat chiffré.
# - Les écarts peuvent être discutés au regard de la division sexuée des activités et des goûts.
# - Ces relations sont des associations descriptives, pas des effets causaux :
#   d'autres caractéristiques peuvent expliquer les différences observées.
#   Les résultats concernent cet extrait non pondéré de l'enquête de 2003.

# Fin du corrigé.
