# Depuis la racine du projet : Rscript tp/serie-02-analyse-multivariee/verifier_serie02.R
# Teste les énoncés et corrigés indépendamment, y compris les assertions numériques.
base <- "tp/serie-02-analyse-multivariee"
if (!dir.exists(base)) stop("Lancer depuis la racine du projet.")
for (p in c("questionr", "FactoMineR")) if (!requireNamespace(p, quietly=TRUE)) stop("Installer ", p)
e <- list.files(file.path(base,"enonces"),pattern="\\.R$",full.names=TRUE)
corriges <- list.files(file.path(base,"corriges"),pattern="\\.R$",full.names=TRUE)
stopifnot(length(e)==10L, identical(basename(e),basename(corriges)))
questions <- function(f) sub("^# (Q[0-9]{2})\\..*$","\\1", grep("^# Q[0-9]{2}\\.",readLines(f,encoding="UTF-8"),value=TRUE))
for(i in seq_along(e)) stopifnot(identical(questions(e[i]),questions(corriges[i])),length(questions(e[i]))==12L)
res <- lapply(c(e,corriges),function(f){
  cat("Vérification :",f,"\n"); w <- character()
  err <- tryCatch({parse(f,encoding="UTF-8"); withCallingHandlers(source(f,local=new.env(parent=globalenv()),encoding="UTF-8"),
    warning=function(x){w <<- c(w,conditionMessage(x)); invokeRestart("muffleWarning")}); NA_character_},error=function(x) conditionMessage(x))
  data.frame(fichier=f,reussi=is.na(err),erreur=err,avertissements=paste(unique(w),collapse=" | "))
})
bilan <- do.call(rbind,res); dir.create("resultats/serie-02",recursive=TRUE,showWarnings=FALSE)
write.csv(bilan,"resultats/serie-02/verification.csv",row.names=FALSE)
print(bilan,row.names=FALSE); if(any(!bilan$reussi)) stop("Des scripts ont échoué : voir verification.csv")
cat("Tous les scripts ont été exécutés. Lire les avertissements éventuels.\n")
