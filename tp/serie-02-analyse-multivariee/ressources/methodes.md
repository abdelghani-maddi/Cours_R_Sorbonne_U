# Repères méthodologiques — série 02

## 1. Choisir la méthode avant d’ouvrir R

| Question empirique | Données | Méthode | Résultat principal |
| --- | --- | --- | --- |
| Quelles dimensions résument des indicateurs quantitatifs corrélés ? | Plusieurs variables numériques | ACP | Scores, corrélations variables-axes, contributions, cos² |
| Quels profils s’opposent dans un tableau croisé ? | Deux variables qualitatives | AFC | Écarts à l’indépendance, profils lignes/colonnes, axes |
| Comment des pratiques qualitatives s’organisent-elles simultanément ? | Plusieurs variables qualitatives | ACM | Positions des modalités et individus, contributions, cos² |
| Quelle différence de moyenne est associée à des caractéristiques ? | Réponse numérique | Régression linéaire | Coefficients dans l’unité de la réponse, IC, prédictions |
| Quels contrastes de probabilité ou de cote sont associés à des caractéristiques ? | Réponse binaire | Logistique | Log-odds, OR, IC, probabilités prédites |

Les méthodes factorielles sont exploratoires. Les modèles de régression sont orientés par une variable réponse. Aucun de ces outils ne produit une conclusion causale sans hypothèses d’identification et un dispositif adéquats.

## 2. Préparer une analyse reproductible (jour 01)

L’unité d’observation et les modalités sont vérifiées avant de calculer. `table(x, useNA = "ifany")` expose les NA ; `complete.cases()` sélectionne les lignes renseignées sur les variables désignées. Il faut annoncer l’effectif initial, retenu et exclu. Ne pas recoder NA en « non ». `factor()` et `relevel()` fixent les modalités et références. Les références par défaut dépendent des niveaux et des contrastes : les afficher.

Dans RStudio, ouvrir le `.Rproj` plutôt que changer de répertoire par un chemin personnel. Utiliser les sections du script (`# Titre ----`), l’autocomplétion, `?nom_de_fonction`, `str()`, `names()` et `View()` en interaction. Le raccourci de redémarrage (Ctrl+Maj+F10, ou selon le système) permet de tester l’autonomie du script. `sessionInfo()` documente l’environnement.

## 3. ACP : projection, axes et lecture (jour 02)

Soit Z le tableau centré-réduit et v1 un vecteur de longueur 1. Le score du premier axe est Z v1 ; v1 est choisi pour maximiser la variance des scores. La deuxième direction maximise la variance parmi les directions orthogonales à la première. Les valeurs propres sont les variances des composantes ; leur somme est égale au nombre de variables standardisées. La part d’inertie d’un axe est sa valeur propre divisée par la somme.

Dans `prcomp(X, scale. = TRUE)`, `sdev^2` donne les valeurs propres, `rotation` les directions, `x` les scores des individus. Pour des variables standardisées, les corrélations avec les axes valent rotation × écart-type de chaque composante. Le cercle des corrélations est construit à partir de ces corrélations. La contribution d’une variable à un axe vaut 100 × coefficient de rotation² ; son cos² vaut la corrélation au carré. Le cos² du plan est la somme sur ses deux axes. Les contributions disent qui construit l’axe ; les cos² disent si le plan représente bien le point. Une région extrême sur un axe n’est pas nécessairement atypique sur toutes les dimensions. Le signe est arbitraire : inverser toutes les coordonnées d’un axe ne change rien au résultat.

## 4. AFC : profils et distance du khi-deux (jour 03)

À partir du tableau d’effectifs N, diviser chaque cellule par la somme de sa ligne donne les profils lignes. Sous indépendance, l’effectif attendu vaut total ligne × total colonne / total général. Le résidu de Pearson vaut (observé − attendu)/racine(attendu). Une cellule positive indique une surreprésentation relativement à l’indépendance, pas nécessairement un effectif élevé.

`FactoMineR::CA(tab, graph = FALSE)` fournit `eig`, `row$coord`, `row$contrib`, `row$cos2` et les équivalents `col`. L’inertie totale vaut χ² / total. La géométrie compare les profils en tenant compte des masses ; revenir aux tableaux pour vérifier une opposition. Deux points proches dans un nuage de lignes (ou de colonnes) ont des profils proches dans le plan, dans la mesure de leur représentation. Ne pas interpréter la distance d’une ligne à une colonne comme la distance entre deux individus.

## 5. ACM : modalités, individus et variables supplémentaires (jours 04–05)

Pour J variables qualitatives et K modalités au total, chaque personne est codée par J indicatrices égales à 1 parmi K colonnes. L’ACM sur le tableau disjonctif complet généralise l’analyse des correspondances à ces variables. L’inertie brute totale est K/J − 1 dans l’ACM ordinaire sur indicatrices, sans exclusion de modalités ni autres corrections. Les proportions d’inertie brutes sont donc tributaires du codage : les mêmes seuils que pour une ACP ne sont pas appropriés.

`MCA(X, graph = FALSE)` fournit `eig`, `var$coord`, `var$contrib`, `var$cos2` et `ind$coord`. Lire les modalités contributrices sur les deux pôles de chaque axe, puis leur cos² et leur fréquence. Deux modalités de la même variable sont exclusives ; une proximité entre modalités de variables distinctes doit être vérifiée par des cooccurrences. Les modalités rares peuvent être éloignées mais instables. Une modalité éloignée n’est pas nécessairement fortement contributrice.

Ajouter des variables supplémentaires avec `quanti.sup` ou `quali.sup` permet de les projeter sans construire les axes avec elles. Comparer deux ACM sur les mêmes individus ; si les axes changent, examiner une matrice de corrélations de scores plutôt que les signes seuls. Si les valeurs propres sont proches, l’orientation des axes peut être instable. Une modalité « manquant » représente le processus de non-réponse et ne remplace pas l’information absente.

## 6. Régression linéaire (jour 06)

Le modèle de moyenne E(Y|X) = beta0 + beta1 X + ... s’interprète dans l’unité de Y. Pour une variable indicatrice, beta compare la moyenne estimée à celle de la référence, à autres variables fixées. Pour `age10 = (age - 40)/10`, beta représente une différence par décennie et l’intercept est défini à 40 ans et dans les références des facteurs.

`lm()`, `summary()`, `confint()` et `predict(..., interval = "confidence")` sont les commandes de base. L’intervalle de confiance d’une moyenne conditionnelle n’est pas l’intervalle de prédiction individuelle. `plot(modele, which = 1:2)` aide à examiner spécification de la moyenne, variance et normalité des résidus ; `cooks.distance()` repère l’influence. Le diagnostic peut conduire à une autre spécification ou à une inférence robuste, pas à une suppression automatique. Le test F entre modèles emboîtés exige un échantillon commun.

## 7. Logistique : lire les échelles (jours 07–08)

La probabilité p, la cote p/(1−p) et le logit log(p/(1−p)) sont trois échelles. `glm(y ~ x, family = binomial())` modélise le logit. `predict(..., type = "link")` renvoie ce prédicteur ; `type = "response"` donne la probabilité ; `plogis()` applique le lien inverse.

Exemple fictif : p passe de 0,20 à 0,40. La différence vaut 20 points, le rapport de probabilités vaut 2, l’OR vaut (0,40/0,60)/(0,20/0,80) = 2,67. Pour une variation d’une unité de X, exp(beta) multiplie la cote ; un OR de 1,5 ne signifie pas une probabilité multipliée par 1,5. Si un facteur a trois modalités, deux coefficients comparent les deux autres à la référence. L’IC de Wald pour le log-odds est beta ± 1,96 × SE ; exponentier ses bornes donne l’IC de l’OR. Il s’agit d’une approximation, fragile en présence de cellules rares, séparation ou faible effectif.

Les coefficients ajustés sont conditionnels aux covariables, et l’OR n’est pas collapsible : l’OR marginal et l’OR conditionnel peuvent différer même sans confusion. Un changement entre modèles n’est donc pas un pourcentage d’effet expliqué. `anova(m1, m2, test = "Chisq")` compare les modèles emboîtés sur les mêmes observations. `AIC()` aide à comparer les spécifications ; il ne valide pas leur interprétation causale. L’ajustement interne et la prédiction hors échantillon sont deux objectifs distincts.

## 8. Probabilités, interaction et incertitude (jour 09)

Dans un modèle âge × sexe, le coefficient de sexe s’interprète à age10 = 0 (40 ans). Le rapport de cotes par décennie vaut exp(beta_age) dans la référence et exp(beta_age + beta_interaction) dans l’autre groupe. Exp(beta_interaction) est leur ratio. Sur l’échelle des probabilités, l’écart peut varier même en l’absence d’interaction sur le logit.

Construire un `newdata` dont les facteurs possèdent les mêmes niveaux que ceux du modèle ; tenir compte des combinaisons peu observées. Les IC ponctuels sur la probabilité sont obtenus en calculant les bornes sur le logit, puis en appliquant `plogis()`. Un écart entre deux prédictions partage les paramètres estimés : utiliser la covariance de ces paramètres (méthode delta dans le TP) plutôt que soustraire les bornes des deux intervalles.

La standardisation moyenne les prédictions de chaque modalité sur une distribution commune des autres caractéristiques. Elle fournit un contraste ajusté dépendant du modèle, du choix de population et du support. Elle ne transforme pas automatiquement une association en effet causal.

## 9. Rédiger un résultat (jour 10)

Un résultat doit préciser : unité, population, effectif, variable et référence, unité de comparaison, incertitude et limites. Pour un axe, citer plusieurs contributions, leurs signes et la qualité de représentation. Pour une logistique, donner l’OR avec IC mais aussi des probabilités de profils définis. Distinguer différence en points de pourcentage et variation relative. Ne pas extrapoler à d’autres populations ni confondre association, prédiction et causalité.

Voir [données et documentation](donnees.md) pour les sources et aides officielles.
