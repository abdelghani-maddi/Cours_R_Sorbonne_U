# Jeu d'enquête SIMULE pour la série 01 bis. Aucune personne réelle.
# Une ligne = une personne. Les données sont recréées à chaque TP.
library(dplyr)
library(tidyr)
library(tibble)
library(gtsummary)
library(gt)

enquete_01bis <- function() {
  set.seed(742)
  n <- 720L
  strate <- factor(rep(c("Centre", "Périphérie", "Rural"), each = 240))
  grappe <- factor(rep(seq_len(60), each = 12))
  zone <- strate
  sexe <- factor(sample(c("Femmes", "Hommes"), n, replace = TRUE),
                 levels = c("Femmes", "Hommes"))
  age <- sample(18:79, n, replace = TRUE)
  niveau <- factor(sample(c("Secondaire", "Supérieur court", "Supérieur long"),
                          n, replace = TRUE, prob = c(.46, .32, .22)),
                   levels = c("Secondaire", "Supérieur court", "Supérieur long"))
  statut <- factor(sample(c("En emploi", "Sans emploi", "Retraite"), n, replace = TRUE,
                          prob = c(.62, .18, .20)))
  groupe <- factor(ifelse(age < 40, "18–39 ans", ifelse(age < 60, "40–59 ans", "60–79 ans")),
                    levels = c("18–39 ans", "40–59 ans", "60–79 ans"))
  p <- plogis(-.15 - .025 * (age - 40) + .55 * (niveau != "Secondaire") +
              .4 * (sexe == "Hommes") + .3 * (zone == "Centre"))
  sport <- rbinom(n, 1, p)
  culture <- rbinom(n, 1, plogis(-.3 + .8 * (niveau != "Secondaire") + .4 * (zone == "Centre")))
  heures <- round(pmax(0, rnorm(n, 5 + 2 * sport, 2.5)), 1)
  depenses <- round(rlnorm(n, 3.2 + .35 * culture, .9), 2)
  satisfaction <- factor(sample(c("Très insatisfait", "Insatisfait", "Neutre", "Satisfait", "Très satisfait"),
                                 n, replace = TRUE, prob = c(.07, .13, .22, .40, .18)),
                         levels = c("Très insatisfait", "Insatisfait", "Neutre", "Satisfait", "Très satisfait"),
                         ordered = TRUE)
  acces <- factor(sample(levels(satisfaction), n, replace = TRUE), levels = levels(satisfaction), ordered = TRUE)
  # Les trois indicateurs sont des réponses multiples : 0 = non coché, 1 = coché.
  motif_cout <- rbinom(n, 1, .40)
  motif_temps <- rbinom(n, 1, .54)
  motif_distance <- rbinom(n, 1, .31)
  # Une non-réponse à la question multiple rend les trois items manquants.
  nr <- sample(seq_len(n), 45)
  motif_cout[nr] <- motif_temps[nr] <- motif_distance[nr] <- NA_integer_
  sport[sample(seq_len(n), 24)] <- NA_integer_
  heures[sample(seq_len(n), 32)] <- NA_real_
  depenses[sample(seq_len(n), 46)] <- NA_real_
  satisfaction[sample(seq_len(n), 18)] <- NA
  # Poids et plan fictifs pour l'exercice uniquement, sans population réelle.
  poids <- ifelse(zone == "Centre", 1.4, ifelse(zone == "Périphérie", 2.5, 4))
  tibble(id = seq_len(n), sexe, age, groupe, niveau, statut, zone, sport, culture,
         heures, depenses, satisfaction, acces, motif_cout, motif_temps, motif_distance,
         strate, grappe, poids)
}

# On sépare les données numériques des objets de présentation.
table_profil <- function(d, by = sexe) {
  tbl_summary(d, by = {{ by }},
    include = c(age, heures, depenses, niveau, statut, sport, culture),
    type = list(c(age, heures, depenses) ~ "continuous", c(sport, culture) ~ "dichotomous"),
    value = list(sport ~ 1, culture ~ 1),
    label = list(age ~ "Âge (années)", heures ~ "Loisirs (h/semaine)",
                 depenses ~ "Dépenses de loisirs (€/mois)", niveau ~ "Niveau d'études",
                 statut ~ "Situation", sport ~ "Pratique sportive", culture ~ "Pratique culturelle"),
    statistic = list(age ~ "{mean} ({sd})", heures ~ "{mean} ({sd})",
                     depenses ~ "{median} [{p25} ; {p75}]", all_categorical() ~ "{n}/{N} ({p}%)"),
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0,0,1)),
    missing = "ifany", missing_text = "Non renseigné") |>
    add_overall(last = FALSE, col_label = "**Ensemble**  \nN = {N}") |>
    add_n(statistic = "{N_nonmiss}")
}

export_html <- function(x, out, nom) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  gtsave(as_gt(x), filename = file.path(out, paste0(nom, ".html")))
  invisible(x)
}

# Extraire une valeur-p numérique non arrondie du corps du tableau.
p_brute <- function(x, var) {
  z <- x$table_body
  z$p.value[z$variable == var & !is.na(z$p.value)][1L]
}

# V de Cramér non corrigé, à interpréter avec la taille du tableau et le contexte.
cramer_v <- function(tab) {
  stopifnot(nrow(tab) > 1, ncol(tab) > 1, all(rowSums(tab)>0), all(colSums(tab)>0))
  chi <- suppressWarnings(chisq.test(tab, correct = FALSE))
  sqrt(as.numeric(chi$statistic) / (sum(tab) * min(nrow(tab)-1, ncol(tab)-1)))
}
