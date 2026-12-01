# Série 02 — Jour 01
# Reprendre une enquête et préparer une analyse
# M2 Sociologie, Évaluation et conseil — Sorbonne Université
# Durée indicative : 3 h
# Exécuter depuis la racine du projet RStudio.
# Copier cet énoncé dans travaux/j01_nom.R.
# Conserver les numéros et rédiger les interprétations en commentaires.
# Aide et repères : tp/serie-02-analyse-multivariee/ressources/methodes.md

# Le travail porte sur l'extrait Histoire de vie 2003. On s'intéresse aux pratiques de loisirs et à leurs relations avec les caractéristiques sociales. Avant toute analyse, fixer l'unité d'observation, l'événement, les dénominateurs et l'échantillon.
# Les raccourcis RStudio : Ctrl+Entrée pour une ligne, Ctrl+Maj+Entrée pour exécuter le document avec affichage, Ctrl+Maj+F10 pour redémarrer R (Cmd à la place de Ctrl selon le système ; vérifier Tools > Keyboard Shortcuts Help). Utiliser ?fonction, l'autocomplétion et les sections du script (ligne terminée par ----).

# Préparation ----
source("tp/serie-02-analyse-multivariee/ressources/outils.R", local = TRUE)
d <- charger_hdv()
out <- "resultats/serie-02/j01"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Questions ----
# Q01. Ouvrir l’aide de hdv2003. Afficher les dimensions, les noms et la structure. Quelle est l’unité d’observation ? Quel est le millésime ?
# Votre code et votre interprétation :

# Q02. Vérifier que id est unique et sans NA. Expliquer pourquoi le nombre de lignes seul ne suffit pas.
# Votre code et votre interprétation :

# Q03. Construire un tableau des types et des nombres de valeurs manquantes de sexe, age, nivetud, sport et heures.tv.
# Votre code et votre interprétation :

# Q04. Afficher les modalités de sport et leurs effectifs, NA compris. Identifier précisément ce que mesure cette variable.
# Votre code et votre interprétation :

# Q05. Recoder sport en 0/1 (1 = oui). Vérifier le recodage par un tableau croisé, sans transformer les NA en 0.
# Votre code et votre interprétation :

# Q06. Calculer la proportion brute de pratiquants et le nombre d’observations utilisées. Pourquoi le dénominateur est-il important ?
# Votre code et votre interprétation :

# Q07. Croiser sport et sexe. Calculer les pourcentages au sein de chaque modalité de sexe. Énoncer une comparaison en points de pourcentage.
# Votre code et votre interprétation :

# Q08. Comparer les distributions d’âge des personnes qui pratiquent ou non. Exporter un boxplot ; signaler ce que la médiane ne dit pas.
# Votre code et votre interprétation :

# Q09. Construire un échantillon complet sur sport, âge, sexe, niveau d’études. Quantifier les exclusions et comparer la proportion de sportifs avant/après.
# Votre code et votre interprétation :

# Q10. Vérifier les références de sexe et niveau. Changer une référence pour voir l’ordre des modalités et expliquer l’intérêt.
# Votre code et votre interprétation :

# Q11. Exporter le diagnostic CSV et l’échantillon RDS. Relire le RDS et vérifier qu’il est identique.
# Votre code et votre interprétation :

# Q12. Écrire quatre lignes sur la portée des résultats (date, sélection, pondération, causalité). Redémarrer R et exécuter le script.
# Votre code et votre interprétation :
