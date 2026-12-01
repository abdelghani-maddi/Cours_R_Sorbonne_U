# Série 02 — Jour 06
# Régression linéaire : une réponse quantitative
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h 30
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j06_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# On étudie le nombre d'heures quotidiennes passées devant la télévision. Une régression linéaire estime une moyenne conditionnelle ; la pente est exprimée en unités de la réponse par unité du prédicteur. L'âge est exprimé par décennies autour de 40 ans. Les coefficients ajustés décrivent des associations à covariables fixées, non des effets causaux. Examiner résidus et observations influentes ; les heures sont bornées et peuvent être asymétriques.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j06"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Préparer une base de cas complets sur heures.tv, âge, sexe, niveau d’études. Créer age10 = (age − 40)/10. Vérifier les références et effectifs.
# Votre code et votre interprétation :

# Q02. Décrire la relation brute entre âge et télévision : corrélation, nuage de points, distribution de la réponse. Pourquoi la corrélation ne résume-t-elle pas tout ?
# Votre code et votre interprétation :

# Q03. Estimer tv ~ age10. Interpréter intercept et pente en heures par décennie. Calculer la même pente en minutes.
# Votre code et votre interprétation :

# Q04. Retrouver la pente par covariance/variance. Vérifier que la moyenne des résidus est proche de zéro.
# Votre code et votre interprétation :

# Q05. Estimer le modèle ajusté pour sexe et niveau. Afficher les coefficients et leurs intervalles de confiance. Lire la première référence.
# Votre code et votre interprétation :

# Q06. Comparer les deux pentes d’âge sur exactement le même échantillon. Pourquoi un changement de coefficient n’établit-il pas une médiation ?
# Votre code et votre interprétation :

# Q07. Comparer R², R² ajusté et test F des modèles emboîtés. Que mesure un R² de 0,10 ?
# Votre code et votre interprétation :

# Q08. Prédire la moyenne pour deux âges (30 et 60 ans) à sexe et niveau de référence identiques. Calculer la différence.
# Votre code et votre interprétation :

# Q09. Comparer intervalle de confiance de la moyenne et intervalle de prédiction individuelle pour les mêmes profils.
# Votre code et votre interprétation :

# Q10. Exporter résidus vs valeurs ajustées et graphique Q-Q. Identifier ce que chaque graphique permet de diagnostiquer.
# Votre code et votre interprétation :

# Q11. Repérer les cinq plus grandes distances de Cook, puis ajuster une variante sans ces observations. Pourquoi ne pas les supprimer automatiquement ?
# Votre code et votre interprétation :

# Q12. Exporter un tableau de coefficients et rédiger un résultat avec unité, échantillon, intervalle et réserve méthodologique.
# Votre code et votre interprétation :
