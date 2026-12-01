# Série 02 — Jour 09
# Probabilités prédites, standardisation et interactions
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j09_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Une interaction âge × sexe permet à la pente du logit de différer selon le groupe. Dans un modèle sans interaction sur le logit, les écarts de probabilité peuvent déjà varier avec l'âge. Le coefficient d'interaction ne suffit donc pas pour interpréter l'interaction sur l'échelle des probabilités. Présenter des profils comparables, leur incertitude et le support observé. Les probabilités standardisées décrivent un contraste ajusté sous le modèle, non un effet causal.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j09"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Construire les modèles additif et avec interaction âge × sexe, ajustés sur le niveau. Examiner la formule et les coefficients.
# Votre code et votre interprétation :

# Q02. Comparer les modèles par test de rapport de vraisemblance. Interpréter le coefficient d’interaction comme rapport de deux OR par décennie.
# Votre code et votre interprétation :

# Q03. Calculer les OR d’âge par décennie dans les deux groupes. Retrouver la somme des coefficients sur l’échelle du logit.
# Votre code et votre interprétation :

# Q04. Examiner la plage d’âge par sexe. Définir une grille de valeurs dans leur support commun. Fixer le niveau d’études à une modalité réellement observée.
# Votre code et votre interprétation :

# Q05. Calculer les prédictions du modèle additif et du modèle avec interaction. Vérifier que les probabilités se situent dans [0,1].
# Votre code et votre interprétation :

# Q06. Construire les IC ponctuels à 95 % pour les probabilités du modèle avec interaction en passant par l’échelle du logit.
# Votre code et votre interprétation :

# Q07. Tracer les deux courbes du modèle avec interaction et leurs IC. Indiquer le niveau d’études fixé et les références.
# Votre code et votre interprétation :

# Q08. À trois âges dans le support commun, calculer l’écart de probabilité en points dans chaque modèle. Pourquoi l’écart peut-il varier dans m0 ?
# Votre code et votre interprétation :

# Q09. Calculer l’IC d’un écart de probabilité à l’âge médian, par méthode delta à partir de la matrice de variance-covariance. Pourquoi ne pas soustraire les bornes des IC ?
# Votre code et votre interprétation :

# Q10. Calculer des probabilités moyennes standardisées sur la distribution observée d’âge et de niveau, pour chaque modalité de sexe. Comparer aux proportions brutes.
# Votre code et votre interprétation :

# Q11. Exporter les prédictions et le tableau des probabilités standardisées. Vérifier l’alignement des noms et l’ordre des modalités.
# Votre code et votre interprétation :

# Q12. Rédiger un résultat en distinguant interaction sur le logit, écart de probabilité, incertitude et limites de l’échantillon.
# Votre code et votre interprétation :
