# SERIE 01 BIS — JOUR 09 — Esthétique, lisibilité, accessibilité et exports
# M2 Sociologie — Évaluation et conseil — Sorbonne Université
# 4 h. À rendre : tableau de publication HTML et Word, fichier Excel de résultats numériques.
# Exécuter depuis la racine du projet. Données simulées sauf indication contraire.
# Conserver les numéros, contrôler les résultats et commenter en français.
# Aide : tp/serie-01-bis-tableaux-descriptifs/ressources/guide.md

source("tp/serie-01-bis-tableaux-descriptifs/ressources/outils.R", local = TRUE)
d <- enquete_01bis()
out <- "resultats/serie-01-bis/j09"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Q01. Construire un tableau mixte avec des tests choisis pour chaque variable. Appliquer le thème français avant construction, puis le réinitialiser.
theme_gtsummary_language("fr",decimal.mark=",",big.mark=" ")
t0 <- table_profil(d) |> add_p(test=list(c(age,heures)~"t.test",depenses~"wilcox.test",all_categorical()~"chisq.test.no.correct"),
 test.args=depenses~list(exact=FALSE),pvalue_fun=label_style_pvalue(digits=3))
reset_gtsummary_theme()
print(t0)
# Un thème modifie des valeurs par défaut pour la session. Le réinitialiser évite des effets sur d'autres scripts.

# Q02. Inspecter show_header_names() avant personnalisation. Définir les en-têtes, la colonne globale et un en-tête englobant uniquement les groupes.
show_header_names(t0)
t1 <- t0 |> modify_header(label="**Caractéristiques**",n="**n renseigné**",
 stat_1="**{level}**  \n N = {n}",stat_2="**{level}**  \n N = {n}",p.value="**p**") |>
 modify_spanning_header(c(stat_1,stat_2)~"**Comparaison selon le sexe**")
print(t1)

# Q03. Ajouter titre et notes de lecture : unités, n/N, méthodes et non-réponse. Ne pas supprimer les notes de test.
t2 <- t1 |> modify_caption("**Tableau 1. Profil et pratiques de loisirs selon le sexe**") |>
 modify_footnote_body(footnote="Médiane [Q1 ; Q3], en euros mensuels.",columns=c(stat_0,stat_1,stat_2),rows=variable=="depenses" & row_type=="label") |>
 modify_source_note("Données simulées ; une ligne de la base = un répondant. Les N peuvent varier selon les non-réponses.")
print(t2)

# Q04. Hiérarchiser les libellés, les modalités et les résultats. Utiliser bold_labels, italicize_levels et bold_p ; expliquer la limite du gras.
t3 <- t2 |> bold_labels() |> italicize_levels() |> bold_p(t=.05)
print(t3)
# Le gras rend un seuil plus visible ; il ne signifie pas un effet substantiel. Éviter les étoiles seules et la couleur comme seul codage.

# Q05. Masquer temporairement la colonne des p-values, puis la réafficher. Contrôler que les valeurs numériques n'ont pas changé.
t4 <- modify_column_hide(t3,columns=p.value)
t5 <- modify_column_unhide(t4,columns=p.value)
stopifnot(identical(t3$table_body,t5$table_body))
print(t4); print(t5)

# Q06. Convertir en gt et construire une charte sobre : police, taille, alignement, séparateurs, lignes alternées discrètes. Conserver les notes.
g <- as_gt(t5) |> tab_options(table.font.names=c("Arial","sans-serif"),table.font.size=12,
 data_row.padding=gt::px(5),column_labels.font.weight="bold",
 table.border.top.color="#22384A",table.border.bottom.color="#22384A",
 row.striping.background_color="#F3F6F8",row.striping.include_table_body=TRUE) |>
 tab_style(style=cell_fill(color="#E5EDF2"),locations=cells_column_labels())
print(g)
# Pas de dégradés multicolores, d'encadrements lourds ni de précision superflue.

# Q07. Exporter le tableau HTML et contrôler le fichier. Expliquer pourquoi l'export garde la présentation alors qu'un CSV ne la garde pas.
gtsave(g,filename=file.path(out,"tableau_1.html"))
stopifnot(file.exists(file.path(out,"tableau_1.html")),file.info(file.path(out,"tableau_1.html"))$size>0)
# Ouvrir dans le navigateur et contrôler en-têtes, notes, unités, alignement et largeur.

# Q08. Exporter un tableau modifiable dans Word avec as_flex_table et flextable. Vérifier que le document est créé, et contrôler le rendu dans Word.
ft <- as_flex_table(t5) |> flextable::fontsize(size=10,part="all") |> flextable::autofit()
flextable::save_as_docx("Tableau 1"=ft,path=file.path(out,"tableau_1.docx"))
stopifnot(file.exists(file.path(out,"tableau_1.docx")))
# Les options gt ne se transfèrent pas automatiquement dans Word ; chaque moteur d'export a ses propres réglages.

# Q09. Produire un classeur Excel avec résultats numériques, données de contrôle et version de lecture. Distinguer les cellules de calcul des chaînes formatées.
num <- d |> group_by(sexe) |> summarise(n=n(),n_h=sum(!is.na(heures)),moy_h=mean(heures,na.rm=TRUE),
 sd_h=sd(heures,na.rm=TRUE),n_s=sum(!is.na(sport)),p_s=mean(sport,na.rm=TRUE),.groups="drop")
tests <- t5$table_body |> filter(!is.na(p.value)) |> select(variable,p.value)
writexl::write_xlsx(list(estimations=num,tests=tests,lecture=as_tibble(t5)),path=file.path(out,"resultats.xlsx"))
stopifnot(file.exists(file.path(out,"resultats.xlsx")))
# Les feuilles estimations/tests sont numériques ; la feuille lecture reproduit des cellules formatées, sans toute la mise en page.

# Q10. Rédiger une checklist de relecture et exporter l'objet gtsummary. Mentionner ce qui doit être vérifié manuellement dans le navigateur, Word et Excel.
saveRDS(t5,file.path(out,"tableau_1.rds")); writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
print(list.files(out))
# Titre autonome, population et source, unités, effectifs et dénominateurs, tests, sens des estimations,
# IC et arrondis cohérents, notes lisibles, contrastes visuels, pas de troncature ni de débordement,
# distinction entre valeurs manquantes, zéros et cases non applicables.
