# Données et documentation

| Jeu | Unité | Utilisation | Précaution |
| --- | --- | --- | --- |
| `hdv2003` (package `questionr`) | Individu (2 000 observations, 20 variables) | Pratiques, AFC, ACM, modèles linéaires et logistiques | Extrait Histoire de vie 2003, sans visée représentative ; poids pédagogique |
| `datasets::swiss` | Région suisse (47 observations, 1888) | ACP des six indicateurs numériques | Ne pas transposer les associations régionales à des individus |

## Variables de hdv2003 mobilisées

| Variable | Sens |
| --- | --- |
| `id` | Identifiant de ligne |
| `age`, `sexe`, `nivetud` | Âge, sexe, niveau d’études atteint |
| `occup` | Occupation actuelle |
| `sport` | Sport ou activité physique pour le plaisir, 12 derniers mois |
| `cinema`, `lecture.bd`, `bricol`, `cuisine` | Cinéma, lecture de BD, bricolage/mécanique, cuisine pour le plaisir (voir documentation pour la période de référence de chaque question) |
| `heures.tv` | Nombre moyen d’heures devant la télévision par jour |
| `poids` | Poids fourni à des fins pédagogiques ; non utilisé |

Les scripts inspectent les niveaux réels avant recodage. `sport01` est une variable calculée, 1 = oui, 0 = non ; les NA sont préservés. `age10` vaut (âge − 40)/10 ; les coefficients d’âge s’expriment par décennie. Pour les analyses factorielles, les modalités des pratiques sont préfixées par le nom de la variable pour éviter la confusion entre « Oui » de plusieurs questions.

## Sources

- [questionr : hdv2003](https://juba.github.io/questionr/reference/hdv2003.html)
- [Documentation détaillée des données et limites de pondération](https://juba.github.io/tidyverse/22-ressources.html#a.3.2.2-jeu-de-donn%C3%A9es-hdv2003)
- [Insee : Histoire de vie, construction des identités](https://www.insee.fr/fr/statistiques/2532244)
- [R : swiss](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/swiss.html)
- [FactoMineR : documentation CRAN](https://cran.r-project.org/web/packages/FactoMineR/refman/FactoMineR.html)
- [R stats : prcomp](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/prcomp.html), [lm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/lm.html), [glm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.html), [predict.glm](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/predict.glm.html).
