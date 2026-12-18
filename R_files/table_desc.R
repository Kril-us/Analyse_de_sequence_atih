

## Tableau descriptif général  en fonction des schémas ----


# 1. Préparation des variables pour le tableau descriptif
Hippo_tab <- Hippo %>%
  mutate(
  # Création des groupes de séances
    GROUPE_NB_RTsein_ = cut(
      NB_RT_Ksein,
      breaks = c(0,4,5, 13, 24, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )),
    # Réordonner les groupes de séances pour mettre "exceptions" à la fin (comme "Other")
    schema_RT = factor(
      GROUPE_NB_RTsein_,
      levels = c(
        "ultra (5)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )
    ),
    # Classes d'âge cliniques
    age_cat = cut(
      age,
      breaks = c(0, 49, 74, Inf),
      labels = c("< 50 ans", "50–74 ans", "≥ 75 ans")
    ),
    # Variable combinée pour la chirurgie
    chirurgie = case_when(
      tumorectomie == 1 & mastectomie == 0 ~ "Tumorectomie",
      mastectomie == 1 & tumorectomie == 0 ~ "Mastectomie",
      tumorectomie == 1 & mastectomie == 1 ~ "Tumorectomie + Mastectomie",
      TRUE ~ "Aucune / Non renseignée"
    ),
    curage_cat = if_else(curage == 1, "Oui", "Non"),
    annee_cat = factor(annee_incidence)
  )

# 2. Thème compact (idéal pour Quarto PDF / HTML / Revealjs)
theme_gtsummary_compact()

# 3. Construction du tableau
tab1 <- Hippo_tab %>%
  select(
    schema_RT,
    annee_cat,
    age_cat,
    type_cancer,
    chirurgie,
    curage_cat,
    tech_RT,
    categ_pmsi,
    taille_centre,
    tps_min,
    Trastu
  ) %>%
  tbl_summary(
    by = schema_RT,
    statistic = list(
      all_categorical() ~ "{n} ({p})",
      all_continuous() ~ "{median} ({p25}–{p75})"
    ),
    digits = list(
      all_categorical() ~ c(0, 1),
      all_continuous() ~ 1
    ),
    missing = "ifany",
    missing_text = "Manquant",
    label = list(
      annee_cat     ~ "Année d'incidence",
      age_cat       ~ "Âge au diagnostic",
      type_cancer   ~ "Type de cancer",
      chirurgie     ~ "Chirurgie mammaire",
      curage_cat    ~ "Curage ganglionnaire",
      tech_RT       ~ "Technique de radiothérapie",
      categ_pmsi    ~ "Statut de l'établissement",
      taille_centre ~ "Volume d'activité du centre",
      tps_min       ~ "Temps de trajet (min), médiane (IQR)",
      Trastu ~ "Trastuzumab"
    )
  ) %>%
  # Ajouter la colonne Total en premier (comme sur l'image)
  add_overall(last = FALSE, col_label = "**Total**  \nN = {N}") %>%
  # Mettre les noms de variables en italique (comme sur l'image)
  italicize_labels() %>%
  # Nettoyer l'en-tête de la première colonne
  modify_header(label = "") %>%
  modify_footnote(all_stat_cols() ~ "n (%) ou Médiane (IQR)")

# 4. Mise en forme publication via {gt}
tab1_gt <- tab1 %>%
  as_gt() %>%
  tab_header(
    title = md("**Tableau 1.** Caractéristiques de la population selon le schéma de radiothérapie (2018–2025)")
  ) %>%
  opt_align_table_header(align = "left") %>%
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(13),
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(1.5),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.hlines.style = "none", # Supprime les lignes horizontales internes
    data_row.padding = px(2)          # Espacement serré
  )

# Affichage dans Quarto
tab1_gt

saveRDS(tab1_gt, file = "rapport_evo_schema/tableau/desc_general.rds")




## Tableau descriptif général  en fonction des années ----


# 1. Préparation des variables pour le tableau descriptif
Hippo_tab <- Hippo %>%
  mutate(
    Trastu = if_else(Trastu ==1,"Trastuzumab","absence", missing="absence"),
  # Création des groupes de séances
    GROUPE_NB_RTsein_ = cut(
      NB_RT_Ksein,
      breaks = c(0,4,5, 13, 24, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )),
    # Réordonner les groupes de séances pour mettre "exceptions" à la fin (comme "Other")
    schema_RT = factor(
      GROUPE_NB_RTsein_,
      levels = c(
        "ultra (5)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )
    ),
    # Classes d'âge cliniques
    age_cat = cut(
      age,
      breaks = c(0, 49, 74, Inf),
      labels = c("< 50 ans", "50–74 ans", "≥ 75 ans")
    ),
    # Variable combinée pour la chirurgie
    chirurgie = case_when(
      tumorectomie == 1 & mastectomie == 0 ~ "Tumorectomie",
      mastectomie == 1 & tumorectomie == 0 ~ "Mastectomie",
      tumorectomie == 1 & mastectomie == 1 ~ "Tumorectomie + Mastectomie",
      TRUE ~ "Aucune / Non renseignée"
    ),
    curage_cat = if_else(curage == 1, "Oui", "Non"),
    annee_cat = factor(annee_incidence)
  )

# 2. Thème compact (idéal pour Quarto PDF / HTML / Revealjs)
theme_gtsummary_compact()

# 3. Construction du tableau
tab2 <- Hippo_tab %>%
  select(
    schema_RT,
    annee_cat,
    age_cat,
    type_cancer,
    chirurgie,
    curage_cat,
    tech_RT,
    categ_pmsi,
    taille_centre,
    tps_min,
    Trastu
  ) %>%
  tbl_summary(
    by = annee_cat,
    statistic = list(
      all_categorical() ~ "{n} ({p})",
      all_continuous() ~ "{median} ({p25}–{p75})"
    ),
    digits = list(
      all_categorical() ~ c(0, 1),
      all_continuous() ~ 1
    ),
    missing = "ifany",
    missing_text = "Manquant",
    label = list(
      schema_RT     ~ "Schéma de RT",
      age_cat       ~ "Âge",
      type_cancer   ~ "Type de cancer",
      chirurgie     ~ "Chirurgie",
      curage_cat    ~ "Curage ganglionnaire",
      tech_RT       ~ "Technique de RT",
      categ_pmsi    ~ "Statut établissement",
      taille_centre ~ "Volume d'activité du centre",
      tps_min       ~ "Médiane du temps de trajet",
      Trastu ~ "Trastuzumab"
    )
  ) %>%
  # Ajouter la colonne Total en premier (comme sur l'image)
  add_overall(last = FALSE, col_label = "**Total**  \nN = {N}") %>%
  # Mettre les noms de variables en italique (comme sur l'image)
  italicize_labels() %>%
  # Nettoyer l'en-tête de la première colonne
  modify_header(label = "") %>%
  modify_footnote(all_stat_cols() ~ "n (%) ou Médiane (IQR)")

# 4. Mise en forme publication via {gt}
tab2_gt <- tab2 %>%
  as_gt() %>%
  tab_header(
    title = md("**Tableau 1.** Caractéristiques de la population selon le schéma de radiothérapie (2018–2025)")
  ) %>%
  opt_align_table_header(align = "left") %>%
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(13),
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(1.5),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.hlines.style = "none", # Supprime les lignes horizontales internes
    data_row.padding = px(2)          # Espacement serré
  )

# Affichage dans Quarto
tab2_gt

saveRDS(tab2_gt, file = "rapport_evo_schema/tableau/desc_general_par_an.rds")




## Tableau descriptif des établissements en fonction des années ----


# 1. Préparation des variables pour le tableau descriptif
Hippo_tab_etab <- Hippo %>%
  mutate(
  # Création des groupes de séances
    GROUPE_NB_RTsein_ = cut(
      NB_RT_Ksein,
      breaks = c(0,4,5, 13, 24, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )),
    # Réordonner les groupes de séances pour mettre "exceptions" à la fin 
    schema_RT = factor(
      GROUPE_NB_RTsein_,
      levels = c(
        "ultra (5)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )
    ),
    annee_cat = factor(annee_incidence)
  )

# 2. Thème compact (idéal pour Quarto PDF / HTML / Revealjs)
theme_gtsummary_compact()

# 3. Construction du tableau
tab_etab <- Hippo_tab_etab %>%
  select(
    annee_cat,
    categ_pmsi,
    taille_centre
  ) %>%
  tbl_summary(
    by = annee_cat,
    statistic = list(
      all_categorical() ~ "{n} ({p})",
      all_continuous() ~ "{median} ({p25}–{p75})"
    ),
    digits = list(
      all_categorical() ~ c(0, 1),
      all_continuous() ~ 1
    ),
    missing = "ifany",
    missing_text = "Manquant",
    label = list(
      categ_pmsi    ~ "Statut établissement",
      taille_centre ~ "Volume d'activité du centre"
    )
  ) %>%
  # Ajouter la colonne Total en premier (comme sur l'image)
  add_overall(last = FALSE, col_label = "**Total**  \nN = {N}") %>%
  # Mettre les noms de variables en italique 
  bold_labels() %>%
  # Nettoyer l'en-tête de la première colonne
  modify_header(label = "") %>%
  modify_footnote(all_stat_cols() ~ "n (%) ou Médiane (IQR)")

# 4. Mise en forme publication via {gt}
tab_etab_gt <- tab_etab %>%
  as_gt() %>%
  tab_header(
    title = md("Table descriptive des centres de radiothérapie public ou d'intérêt collectif (2018–2025)")
  ) %>%
  opt_align_table_header(align = "left") %>%
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(13),
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(1.5),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.hlines.style = "none", # Supprime les lignes horizontales internes
    data_row.padding = px(2)          # Espacement serré
  )

# Affichage dans Quarto
tab_etab_gt

saveRDS(tab_etab_gt, file = "rapport_evo_schema/tableau/desc_etab_par_an.rds")



## Tableau descriptif des C77 en fonction des années ----


# 1. Préparation des variables pour le tableau descriptif
Hippo_tab_ggl <- Hippo %>% filter(ganglions == 1) |> 
  mutate(
  # Création des groupes de séances
    GROUPE_NB_RTsein_ = cut(
      NB_RT_Ksein,
      breaks = c(0,4,5, 13, 24, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )),
    # Réordonner les groupes de séances pour mettre "exceptions" à la fin (comme "Other")
    schema_RT = factor(
      GROUPE_NB_RTsein_,
      levels = c(
        "ultra (5)",
        "hypo modéré (14-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )
    ),
    # Classes d'âge cliniques
    age_cat = cut(
      age,
      breaks = c(0, 49, 74, Inf),
      labels = c("< 50 ans", "50–74 ans", "≥ 75 ans")
    ),
    # Variable combinée pour la chirurgie
    chirurgie = case_when(
      tumorectomie == 1 & mastectomie == 0 ~ "Tumorectomie",
      mastectomie == 1 & tumorectomie == 0 ~ "Mastectomie",
      tumorectomie == 1 & mastectomie == 1 ~ "Tumorectomie + Mastectomie",
      TRUE ~ "Aucune / Non renseignée"
    ),
    curage_cat = if_else(curage == 1, "Oui", "Non"),
    annee_cat = factor(annee_incidence)
  )

# 2. Thème compact (idéal pour Quarto PDF / HTML / Revealjs)
theme_gtsummary_compact()

# 3. Construction du tableau
tab_ggl <- Hippo_tab_ggl %>%
  select(
    schema_RT,
    annee_cat,
    age_cat,
    type_cancer,
    chirurgie,
    curage_cat,
    tech_RT,
    categ_pmsi,
    taille_centre,
    tps_min
  ) %>%
  tbl_summary(
    by = annee_cat,
    statistic = list(
      all_categorical() ~ "{n} ({p})",
      all_continuous() ~ "{median} ({p25}–{p75})"
    ),
    digits = list(
      all_categorical() ~ c(0, 1),
      all_continuous() ~ 1
    ),
    missing = "ifany",
    missing_text = "Manquant",
    label = list(
      schema_RT     ~ "Schéma de RT",
      age_cat       ~ "Âge",
      type_cancer   ~ "Type de cancer",
      chirurgie     ~ "Chirurgie",
      curage_cat    ~ "Curage ganglionnaire",
      tech_RT       ~ "Technique de RT",
      categ_pmsi    ~ "Statut établissement",
      taille_centre ~ "Volume d'activité",
      tps_min       ~ "Médiane de temps de trajet"
    )
  ) %>%
  # Ajouter la colonne Total en premier (comme sur l'image)
  add_overall(last = FALSE, col_label = "**Total**  \nN = {N}") %>%
  # Mettre les noms de variables en italique (comme sur l'image)
  italicize_labels() %>%
  # Nettoyer l'en-tête de la première colonne
  modify_header(label = "") %>%
  modify_footnote(all_stat_cols() ~ "n (%) ou Médiane (IQR)")

# 4. Mise en forme publication via {gt}
tab_ggl_gt <- tab_ggl %>%
  as_gt() %>%
  tab_header(
    title = md("**Tableau 1.** Caractéristiques de la population ganglionnaire selon le schéma de radiothérapie (2018–2025)")
  ) %>%
  opt_align_table_header(align = "left") %>%
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(13),
    table.border.top.color = "black",
    table.border.top.width = px(1.5),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(1.5),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.hlines.style = "none", # Supprime les lignes horizontales internes
    data_row.padding = px(2)          # Espacement serré
  )

# Affichage dans Quarto
tab_ggl_gt

saveRDS(tab_ggl_gt, file = "rapport_evo_schema/tableau/desc_C77_par_an.rds")
