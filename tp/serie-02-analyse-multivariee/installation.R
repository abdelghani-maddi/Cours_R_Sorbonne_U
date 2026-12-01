# Exécuter depuis la racine du projet. Les packages déjà installés sont conservés.
if (getRversion() < "4.2.0") stop("R 4.2 ou plus récent est nécessaire.")
packages <- c("questionr", "FactoMineR")
absents <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(absents)) install.packages(absents, repos = "https://cloud.r-project.org")
absents <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(absents)) stop("Installation incomplète : ", paste(absents, collapse = ", "))
for (d in c("travaux", "resultats/serie-02")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
print(data.frame(package = packages, version = vapply(packages, function(p)
  as.character(packageVersion(p)), character(1))))
