# Série 02 — Jour 10
# Dossier de synthèse : les pratiques de loisirs et leurs différenciations sociales
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 5 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j10_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Question proposée : comment les pratiques de loisirs s'organisent-elles entre elles, et comment la pratique sportive est-elle associée à l'âge, au sexe et au niveau d'études dans l'extrait Histoire de vie 2003 ? L'ACM décrit une structure multivariée ; la régression répond à une autre question, celle d'une association conditionnelle pour une réponse définie. On ne doit pas introduire dans une régression de sport un axe construit avec sport comme prédicteur sans justification : ce serait une fuite de l'information de la réponse.
# Travail à rendre : script autonome, diagnostic des exclusions, tableau de l'ACM, carte, tableau des OR, figure des probabilités et note de 500 à 700 mots. Les deux méthodes doivent répondre à des questions distinctes. Les résultats proposés dans le corrigé constituent une trame de contrôle ; la note rédigée appartient à l'étudiant.

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j10"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Énoncer deux questions empiriques, les variables retenues et l’unité d’observation. Définir la population analysée, l’événement et les limites de l’extrait.
# Votre code et votre interprétation :

# Q02. Construire un tableau des manquants et deux échantillons : ACM actifs + supplémentaires ; logistique complet. Quantifier et justifier les écarts d’effectifs.
# Votre code et votre interprétation :

# Q03. Décrire les cinq pratiques et le niveau d’études pour les échantillons utilisés. Vérifier l’événement binaire et les références.
# Votre code et votre interprétation :

# Q04. Construire l’ACM sur les cinq pratiques, avec âge, sexe et niveau comme variables supplémentaires. Vérifier les colonnes actives et les valeurs propres.
# Votre code et votre interprétation :

# Q05. Exporter une carte et un tableau des modalités : coordonnées, contributions, cos². Nommer les deux axes en justifiant les choix.
# Votre code et votre interprétation :

# Q06. Examiner les positions supplémentaires de sexe, niveau d’études et âge. Rédiger une phrase distincte de l’interprétation des axes actifs.
# Votre code et votre interprétation :

# Q07. Estimer un modèle logistique brut avec sexe et un ajusté avec âge et niveau. Expliquer pourquoi on n’utilise pas comme prédicteur l’axe ACM construit avec sport.
# Votre code et votre interprétation :

# Q08. Exporter les OR et IC des deux modèles avec leurs références et effectifs. Choisir deux coefficients à commenter.
# Votre code et votre interprétation :

# Q09. Produire une figure des probabilités prédites selon l’âge et le sexe, au niveau de référence, en restant dans le support commun.
# Votre code et votre interprétation :

# Q10. Effectuer un contrôle de sensibilité par méthode : ACM sans cuisine sur le même échantillon ; modèle logistique avec âge quadratique. Comparer les résultats.
# Votre code et votre interprétation :

# Q11. Préparer une note de 500 à 700 mots : question, données, résultats de l’ACM, résultats du modèle, limites. Distinguer les deux types de preuve.
# Votre code et votre interprétation :

# Q12. Terminer le dossier : exporter les données préparées et la session R, vérifier les fichiers produits, redémarrer R et réexécuter le script.
# Votre code et votre interprétation :
