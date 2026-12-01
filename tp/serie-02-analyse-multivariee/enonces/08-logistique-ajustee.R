# Série 02 — Jour 08
# Régression logistique multivariée : ajustement et comparaison
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 4 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j08_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Un coefficient d'un modèle ajusté décrit une association conditionnelle aux autres prédicteurs. Une variation d'OR entre deux modèles logistiques ne mesure pas à elle seule une confusion ou une médiation : l'OR est non collapsible. Comparer les modèles emboîtés par test du rapport de vraisemblance sur les mêmes observations. L'AIC sert à une comparaison relative, pas à une validation du modèle.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
a <- base_logit()
out <- "resultats/serie-02/j08"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Décrire l’échantillon, les références et la distribution de l’événement selon niveau d’études. Vérifier les cellules peu remplies.
# Votre code et votre interprétation :

# Q02. Estimer trois modèles : sexe seul ; sexe et âge ; sexe, âge et niveau. Contrôler que les observations sont strictement les mêmes.
# Votre code et votre interprétation :

# Q03. Inspecter model.matrix(m3) : intercept, indicatrices, âge. Faire le lien entre la référence et l’absence de colonne.
# Votre code et votre interprétation :

# Q04. Construire le tableau des OR et des IC de Wald du modèle 3. Identifier une comparaison de niveau et son groupe de référence.
# Votre code et votre interprétation :

# Q05. Comparer l’OR de sexe entre les trois modèles. Écrire une interprétation qui tient compte de la non-collapsibilité.
# Votre code et votre interprétation :

# Q06. Comparer les modèles emboîtés par rapport de vraisemblance et par AIC. Quel modèle est favorisé par chaque critère ?
# Votre code et votre interprétation :

# Q07. Tester le niveau d’études dans son ensemble par comparaison m2/m3. Pourquoi ne pas se limiter à une valeur-p par modalité ?
# Votre code et votre interprétation :

# Q08. Vérifier convergence, coefficients finis et probabilités estimées. Repérer des signes d’instabilité sans fixer un seuil universel.
# Votre code et votre interprétation :

# Q09. Tracer les probabilités prédites par groupes d’âge observés et comparer aux proportions empiriques (avec effectifs). Que vérifie cette comparaison ?
# Votre code et votre interprétation :

# Q10. Ajouter un terme quadratique d’âge. Comparer les deux modèles sur le même échantillon, sans interpréter isolément le terme linéaire.
# Votre code et votre interprétation :

# Q11. Repérer les observations influentes via Cook. Estimer le modèle sans les cinq premières et comparer les OR. Ne pas supprimer sans justification.
# Votre code et votre interprétation :

# Q12. Exporter les trois tableaux de résultats et rédiger une conclusion sur l’ajustement, l’incertitude et les limites.
# Votre code et votre interprétation :
