# Fonctions communes : chargement et preparation des donnees.
# Exécuter les scripts depuis la racine du projet Cours_R_Sorbonne_U.Rproj.
charger_hdv <- function() {
  if (!requireNamespace("questionr", quietly = TRUE)) {
    stop("Exécuter tp/serie-02-analyse-multivariee/installation.R puis redémarrer R.")
  }
  e <- new.env(parent = emptyenv())
  utils::data("hdv2003", package = "questionr", envir = e)
  d <- e$hdv2003
  stopifnot(nrow(d) == 2000L, !anyDuplicated(d$id))
  d
}

# Le sens de l'événement est explicite. Une modalité inattendue déclenche une erreur.
binaire_oui <- function(x) {
  x <- tolower(trimws(as.character(x)))
  stopifnot(all(is.na(x) | x %in% c("oui", "non")))
  as.integer(x == "oui")
}

# Préparer les mêmes observations pour comparer des modèles emboîtés.
base_logit <- function(d = charger_hdv()) {
  x <- data.frame(id = d$id, sport01 = binaire_oui(d$sport),
                  age = d$age, age10 = (d$age - 40) / 10,
                  sexe = factor(d$sexe, ordered = FALSE),
                  niveau = factor(d$nivetud, ordered = FALSE))
  x <- droplevels(x[complete.cases(x), ])
  stopifnot(length(unique(x$sport01)) == 2L, nlevels(x$sexe) == 2L,
            nlevels(x$niveau) > 1L)
  x
}

# Les préfixes empêchent la confusion entre les modalités « Oui » de plusieurs variables.
pratiques <- c("sport", "cinema", "lecture.bd", "bricol", "cuisine")
base_acm <- function(d, variables = pratiques) {
  x <- d[, variables, drop = FALSE]
  for (v in variables) {
    z <- as.character(x[[v]])
    x[[v]] <- factor(ifelse(is.na(z), NA_character_, paste(v, z, sep = ":")))
  }
  droplevels(x)
}

# Intervalles de Wald sur le log-odds, puis transformation exponentielle.
# Ne pas confondre ces intervalles avec ceux du profil de vraisemblance.
table_or <- function(m) {
  b <- coef(summary(m))
  data.frame(terme = rownames(b), log_odds = b[, 1], OR = exp(b[, 1]),
             IC95_bas = exp(b[, 1] - qnorm(.975) * b[, 2]),
             IC95_haut = exp(b[, 1] + qnorm(.975) * b[, 2]),
             p = b[, 4], row.names = NULL)
}

# Éviter les fichiers Rplots.pdf lors de l'exécution non interactive.
sauver_png <- function(fichier, expression) {
  dir.create(dirname(fichier), recursive = TRUE, showWarnings = FALSE)
  png(fichier, width = 1400, height = 1000, res = 150)
  on.exit(dev.off(), add = TRUE)
  force(expression)
  invisible(fichier)
}

carte <- function(coord, labels = rownames(coord), titre = "Plan factoriel",
                  xlab = "Axe 1", ylab = "Axe 2") {
  stopifnot(ncol(coord) >= 2)
  plot(coord[, 1:2, drop = FALSE], type = "n", asp = 1,
       xlab = xlab, ylab = ylab, main = titre,
       xlim = extendrange(c(0, coord[, 1]), f = .15),
       ylim = extendrange(c(0, coord[, 2]), f = .15))
  abline(h = 0, v = 0, col = "grey75", lty = 2)
  points(coord[, 1:2, drop = FALSE], pch = 19, col = "#365B73")
  text(coord[, 1:2, drop = FALSE], labels = labels, pos = 3, cex = .7)
}
