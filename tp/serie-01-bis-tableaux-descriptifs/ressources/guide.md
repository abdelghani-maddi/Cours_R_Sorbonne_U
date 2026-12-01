# Guide pratique — Construire et restituer des tableaux descriptifs

## 1. Le tableau est une réponse à une question, pas une liste de commandes

Définir l'unité (personne, mesure, établissement), la population retenue, l'événement (sport = 1), les groupes et les unités. Un tableau de profil répond à « qui sont les personnes de chaque groupe ? » ; un tableau croisé de pourcentages répond à « quelle proportion de chaque groupe présente la caractéristique ? ». Inverser les lignes et les colonnes peut modifier la question. Présenter les effectifs valides et les non-réponses. Ne jamais présenter un extrait pédagogique comme une estimation représentative de la population française.

## 2. Les statistiques et les formats

| Type de variable | Statistique utile | Vigilance |
| --- | --- | --- |
| Quantitative, distribution relativement symétrique | Moyenne (écart-type) | L'écart-type décrit la dispersion des observations, pas l'incertitude de la moyenne. |
| Quantitative, asymétrique | Médiane [Q1 ; Q3], éventuellement P10/P90 | Ne pas appeler les quartiles « intervalle de confiance ». |
| Nominale | n/N (%) par modalité | Définir N ; les valeurs manquantes peuvent être exclues du dénominateur. |
| Ordinale | Distribution par modalités ordonnées | Un code numérique ne crée pas une échelle d'intervalle. |
| Dichotomique | n/N (%) de l'événement nommé | Indiquer la modalité affichée et ne pas assimiler NA à non. |
| Réponse multiple | Part des répondants qui ont choisi chaque item | Les pourcentages peuvent dépasser 100 % au total ; distinguer personnes et mentions. |

Exemple de départ (exécuter depuis la racine du projet) :

```r
source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R")
d <- enquete_01bis()

t <- d |>
  tbl_summary(
    by = sexe,
    include = c(age, heures, depenses, niveau, sport),
    type = list(c(age, heures, depenses) ~ "continuous",
                sport ~ "dichotomous"),
    value = sport ~ 1,
    statistic = list(c(age, heures) ~ "{mean} ({sd})",
                     depenses ~ "{median} [{p25} ; {p75}]",
                     all_categorical() ~ "{n}/{N} ({p}%)"),
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 0, 1)),
    label = list(heures ~ "Heures de loisirs/semaine",
                 depenses ~ "Dépenses de loisirs (€/mois)",
                 sport ~ "Pratique sportive"),
    missing = "ifany",
    missing_text = "Non renseigné",
    missing_stat = "{N_miss} ({p_miss}%)"
  ) |>
  add_overall() |>
  add_n()
t
show_header_names(t)
```

Le N de l'en-tête peut compter toutes les personnes du groupe et le N des cellules seulement celles dont la variable est renseignée. Les arguments `include`, `type`, `value`, `statistic`, `digits`, `label`, `sort`, `percent`, `missing`, `missing_text`, `missing_stat` contrôlent des aspects distincts. `continuous2` place plusieurs statistiques sur des lignes ; `tbl_wide_summary()` met les statistiques en colonnes. Dans `tbl_summary`, les noms entre accolades demandent des statistiques ; `{p25}` et `{p75}` utilisent la convention de quantiles type 2. Les arrondis ne doivent jamais servir aux calculs de contrôle.

## 3. Tableaux croisés : trois questions différentes

Pour un effectif n(i,j) :

- Pourcentage en ligne = n(i,j) / total de la ligne i. Exemple : part de sportifs dans chaque niveau d'études.
- Pourcentage en colonne = n(i,j) / total de la colonne j. Exemple : répartition des niveaux d'études parmi les sportifs.
- Pourcentage en cellule = n(i,j) / total général. Exemple : part de l'échantillon ayant à la fois un niveau donné et une pratique sportive.

Les marges et les valeurs manquantes doivent être comprises. Si une non-réponse est une catégorie explicite du tableau croisé, elle peut aussi entrer dans le test global ; l'exclure ou l'inclure doit être décidé en fonction de la question. Comparer `table()`, `prop.table()`, `addmargins()` et `tbl_cross()`. Un test du khi-deux compare observés et attendus sous indépendance. Les résidus de Pearson indiquent où se situent les écarts ; les résidus standardisés tiennent compte des marges. La taille d'association V de Cramér est la racine de χ² divisé par N × min(nombre de lignes − 1, nombre de colonnes − 1). V n'a pas de sens directionnel et son ampleur doit être contextualisée.

## 4. Choisir les tests : une aide à la décision

| Situation | Hypothèse visée / outil | Vérifications |
| --- | --- | --- |
| Deux groupes indépendants, moyenne | Welch (`t.test`), Student si variance commune justifiée | Indépendance, dispersion, observations extrêmes et effectifs |
| Deux groupes indépendants, rangs | Wilcoxon-Mann-Whitney (`wilcox.test`) | Rangs et distributions ; ne teste pas toujours une différence de médianes |
| Trois groupes ou plus, moyennes | ANOVA ou Welch (`oneway.test`) | Variances, indépendance ; un test global ne localise pas les écarts |
| Trois groupes ou plus, rangs | Kruskal-Wallis (`kruskal.test`) | Forme des distributions et comparaisons post-hoc |
| Deux variables catégorielles | Khi-deux ou Fisher | Effectifs attendus, cellules rares, marges |
| Mesures quantitatives appariées | Test t apparié, Wilcoxon apparié | Même identifiant, paires complètes, distribution des différences |
| Événement binaire apparié | McNemar | Paires discordantes et transition avant/après |
| Plan de sondage complexe | Tests adaptés (`svy.t.test`, `svy.chisq.test`, etc.) | Poids, strates, grappes et domaines |

`add_p()` produit un test par variable ; choisir `test=` explicitement et `test.args=` pour ses options. Un test global est différent des tests par paires. Inspecter les avertissements et notes de méthode. Éviter de tester mécaniquement toutes les colonnes d'une table de profil ; ne pas choisir une méthode ou un découpage après inspection du p minimal.

## 5. Estimation, précision, significativité et multiplicité

- Un écart de moyenne s'exprime dans l'unité de la variable ; une différence de proportions de 0,08 correspond à 8 points de pourcentage. Le ratio de proportions et le rapport de cotes sont deux autres mesures, pas des différences absolues.
- Un IC à 95 % est construit par une procédure ayant une couverture de 95 % dans des répétitions du dispositif sous les hypothèses pertinentes. Il ne contient pas 95 % des observations ; un IC fréquentiste calculé ne donne pas une probabilité de 95 % à une valeur fixe.
- `add_ci()` produit les IC de statistiques descriptives (moyennes, proportions) ; `add_difference()` donne un contraste entre groupes, son IC et le test associé. La SMD exprime un contraste standardisé sans unité. Vérifier le sens de soustraction ; inverser les références change le signe de l'écart et inverse un ratio.
- `add_q(method = "holm")` ajuste une famille de p-values en contrôlant l'erreur familiale. BH vise le contrôle du taux de fausses découvertes sous conditions. Ces p-values ajustées ne transforment pas les IC ordinaires en intervalles simultanés.
- « Non significatif » ne signifie pas « identique ». Une valeur-p ne mesure ni l'ampleur d'un effet, ni la probabilité que l'hypothèse nulle soit vraie. Présenter écarts, IC, n et contexte. Ne pas prendre une association pour un effet causal.

## 6. Pondération et dépendance

Un poids de sondage n'est pas un nombre de lignes à dupliquer. La proportion pondérée est la somme des poids des répondants présentant l'événement, divisée par la somme des poids des répondants valides. Une colonne « n observé (% pondéré) » associe deux mesures de nature différente : afficher cette précision. Les erreurs standards des estimations doivent tenir compte du plan (grappes, strates, poids et, lorsqu'elle est connue et pertinente, correction de population finie).

Le TP 07 utilise un plan entièrement fictif pour distinguer ces calculs. `survey::svydesign()` construit le plan, `tbl_svysummary()` produit le tableau, `add_p()` et `add_ci()` utilisent les méthodes adaptées. Pour un domaine de population, préférer `subset()` sur le plan défini plutôt que recréer le plan à partir des seules lignes du domaine.

Pour les mesures répétées, vérifier la clé personne × temps. Un test indépendant ne remplace pas un test apparié. La stratification par âge ou diplôme est une autre opération ; elle ne permet pas de déduire une interaction de la seule comparaison de p-values.

## 7. Tableaux spécialisés et assemblage

| Besoin | Fonction | TP |
| --- | --- | --- |
| Profil mixte global ou par groupe | `tbl_summary()`, `add_overall()`, `add_n()`, `add_stat_label()`, `inline_text()` | 01 |
| Statistiques quantitatives en colonnes | `tbl_wide_summary()` | 01 |
| Items ordinaux aux mêmes modalités | `tbl_likert()` | 02 |
| Tableau de contingence | `tbl_cross()`, `add_p()` | 03 |
| Tests, IC, contrastes et multiplicité | `add_p()`, `add_ci()`, `add_difference()`, `add_q()` | 04–05 |
| Plusieurs sous-populations | `tbl_strata()` | 03, 06, 08 |
| Plan de sondage | `tbl_svysummary()` | 07 |
| Résumer une mesure par des modalités | `tbl_continuous()` | 08 |
| Ajouter une colonne calculée | `add_stat()` | 08 |
| Statistique propre à la question | `tbl_custom_summary()` | 08 |
| Juxtaposer des colonnes | `tbl_merge()` | 07–08 |
| Empiler des blocs de lignes | `tbl_stack()` | 08 |

Pour `add_stat()`, écrire et tester une fonction qui retourne une ligne (ou une ligne par modalité selon l'emplacement choisi) et documenter la statistique. `tbl_custom_summary()` permet de calculer des statistiques sur mesure ; son API est susceptible d'évoluer. Ne pas supposer qu'un test ajouté automatiquement porte sur la statistique personnalisée. Les fonctions de modèles (`tbl_regression()`, `tbl_uvregression()`) et de survie sortent du programme obligatoire de cette série.

## 8. Esthétique et exports professionnels

La lisibilité commence par un titre autonome, des unités, des dénominateurs et des notes. Utiliser une hiérarchie régulière : libellés, modalités, en-têtes de groupes, séparateurs de blocs. Ne pas surcharger avec des décimales ou des codes de couleur. Réserver le gras à un rôle de lecture explicite ; ne pas cacher l'ampleur et l'IC derrière des étoiles.

```r
show_header_names(t)
t2 <- t |>
  modify_header(label = "**Caractéristiques**") |>
  modify_caption("**Tableau 1. Profil selon le sexe**") |>
  modify_spanning_header(c(stat_1, stat_2) ~ "**Groupes**") |>
  bold_labels() |>
  italicize_levels()

# Deux moteurs de sortie différents :
gt::gtsave(as_gt(t2), "resultats/profil.html")
flextable::save_as_docx(
  "Profil" = as_flex_table(t2),
  path = "resultats/profil.docx"
)
```

`modify_footnote_header()`, `modify_footnote_body()`, `modify_source_note()`, `modify_column_hide()`, `modify_column_unhide()`, `modify_fmt_fun()`, `theme_gtsummary_language()` et `reset_gtsummary_theme()` servent à documenter et personnaliser le tableau. `gt` offre des réglages de typographie, bordures, fonds et espacement ; `flextable` permet un export Word éditable, avec ses propres options. Excel doit contenir les valeurs numériques nécessaires au réemploi, et éventuellement une feuille de lecture (via `writexl::write_xlsx()`). `as_tibble()` convertit les cellules de présentation, pas toutes les informations statistiques ni la mise en forme. Exporter aussi les objets RDS et les fichiers numériques distincts.

## 9. Avant de publier

- Le titre, la population et les sources sont explicites.
- Unités, événements, modalités de référence et N valides sont visibles.
- Les statistiques correspondent à leur type ; le dénominateur est contrôlé.
- Les tests et IC sont adaptés à l'échantillon, au plan et à la question.
- Les écarts, intervalles et p-values ne sont pas interprétés comme des effets causaux.
- Le HTML, le Word et les feuilles Excel sont relus dans leur logiciel cible. La vérification automatique de l'exécution ne vérifie pas la mise en page finale ni la qualité de l'interprétation.

## Documentation officielle

- [gtsummary : tutoriel tbl_summary](https://www.danieldsjoberg.com/gtsummary/articles/tbl_summary.html)
- [gtsummary : catalogue de fonctions](https://www.danieldsjoberg.com/gtsummary/reference/index.html)
- [gtsummary : méthodes de comparaison](https://www.danieldsjoberg.com/gtsummary/reference/tests.html)
- [gtsummary : tbl_cross](https://www.danieldsjoberg.com/gtsummary/reference/tbl_cross.html)
- [gtsummary : tbl_svysummary](https://www.danieldsjoberg.com/gtsummary/reference/tbl_svysummary.html)
- [gtsummary : personnalisation et thèmes](https://www.danieldsjoberg.com/gtsummary/articles/themes.html)
- [gt : référence](https://gt.rstudio.com/reference/index.html) · [flextable : référence](https://davidgohel.github.io/flextable/reference/index.html)
- [survey : manuel de référence CRAN](https://cran.r-project.org/web/packages/survey/refman/survey.html)
- [R stats](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/00Index.html)

[Programme](../README.md)
