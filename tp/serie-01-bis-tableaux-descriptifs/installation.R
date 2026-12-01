# Série 01 bis : bibliothèques complémentaires. Exécuter après installation.R à la racine.
if (getRversion() < "4.2.0") stop("R 4.2 ou plus récent est nécessaire.")
packages <- c("questionr", "survey", "smd", "flextable", "officer", "writexl")
absents <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if (length(absents)) install.packages(absents, repos="https://cloud.r-project.org")
absents <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if (length(absents)) stop("Installation incomplète : ", paste(absents,collapse=", "))
for (d in c("travaux", "resultats/serie-01-bis")) dir.create(d,recursive=TRUE,showWarnings=FALSE)
print(data.frame(package=packages,version=vapply(packages,function(p) as.character(packageVersion(p)),character(1))))
