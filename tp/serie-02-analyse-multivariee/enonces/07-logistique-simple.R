# Série 02 — Jour 07
# Régression logistique : probabilité, cote et odds ratio
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j07_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# La réponse binaire vaut 1 si la personne a pratiqué une activité physique pour le plaisir au cours des 12 derniers mois. Une probabilité p se situe entre 0 et 1 ; la cote (odds) vaut p/(1-p), le logit vaut log(p/(1-p)). Dans un modèle logistique, le prédicteur linéaire porte sur le logit, non sur la probabilité. exp(beta) est un rapport de cotes, pas un rapport de probabilités. Dans les comparaisons de modèles, utiliser les mêmes cas complets.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j07"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Vérifier le codage de l’événement, les effectifs et les modalités de sexe. Identifier les dénominateurs.
# Votre code et votre interprétation :

# Q02. Pour deux groupes fictifs ayant des probabilités 0,20 et 0,40, calculer différence de probabilités, rapport de probabilités et OR.
# Votre code et votre interprétation :

# Q03. Transformer ces deux probabilités en logits puis revenir aux probabilités avec plogis. Vérifier la réversibilité.
# Votre code et votre interprétation :

# Q04. Estimer un modèle sans prédicteur. Vérifier que l’intercept transformé restitue la proportion observée.
# Votre code et votre interprétation :

# Q05. Construire le tableau sexe × sport et calculer la proportion et la cote pour chaque groupe. Indiquer le groupe de référence.
# Votre code et votre interprétation :

# Q06. Calculer l’OR brut du deuxième groupe par rapport au premier. Estimer glm(sport01 ~ sexe) et vérifier exp(beta).
# Votre code et votre interprétation :

# Q07. Afficher l’OR, son IC à 95 % et la valeur-p (Wald). Pourquoi un IC qui inclut 1 n’établit-il pas l’égalité des groupes ?
# Votre code et votre interprétation :

# Q08. Prédire une probabilité pour chaque groupe ; comparer aux proportions du tableau. Pourquoi sont-elles identiques ici ?
# Votre code et votre interprétation :

# Q09. Changer la référence de sexe et réestimer. Vérifier le rapport réciproque et la stabilité des probabilités ajustées.
# Votre code et votre interprétation :

# Q10. Estimer un modèle avec age10 seul. Interpréter OR par décennie et calculer l’OR pour 20 ans.
# Votre code et votre interprétation :

# Q11. Calculer les probabilités à 30, 40 et 60 ans. Tracer la courbe sur la plage d’âge observée. Le même OR produit-il la même différence en points ?
# Votre code et votre interprétation :

# Q12. Exporter les coefficients et les probabilités par sexe ; rédiger une phrase sans employer « x fois plus de chances » de façon ambiguë.
# Votre code et votre interprétation :
