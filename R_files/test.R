## stat desc générales ----

# Dataframe avec seulement les patientes avec un nombre de RT correspondant à de l'ultra-fractionnement
df_reg <- Hippo %>%
  group_by(region, semestre_incidence) %>%
  summarise(
    total_rt = sum(NB_RT_Ksein < 10 & NB_RT_Ksein > 4, na.rm = TRUE),
    .groups = "drop"
  )


ggplot(df_reg, aes(x = semestre_incidence, y = total_rt, group = 1)) +
  geom_line(color = "#005b96", linewidth = 1) +
  geom_point(color = "#005b96", size = 1.5) +
  facet_wrap(~region, scales = "free_y") + # Retire scales = "free_y" si tu veux comparer les volumes absolus
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  labs(
    title = "Évolution du nombre de patiente suivant une RT en ultra-fractions par région",
    subtitle = "Entre 5 et 9 RT par patiente",
    x = "Année",
    y = "Nombre de patientes"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# Evolution du nb de RT par region
df_reg_nb_rt <- Hippo %>%
  group_by(region, semestre_incidence) %>%
  summarise(total_rt = sum(NB_RT_Ksein, na.rm = TRUE), .groups = "drop")


ggplot(df_reg_nb_rt, aes(x = semestre_incidence, y = total_rt, group = 1)) +
  geom_line(color = "#005b96", linewidth = 1) +
  geom_point(color = "#005b96", size = 1.5) +
  facet_wrap(~region, scales = "free_y") + # Retire scales = "free_y" si tu veux comparer les volumes absolus
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  labs(
    title = "Évolution du nombre de séances de radiothérapie par région",
    subtitle = "nombre de RT et pas de patientes",
    x = "Année",
    y = "Nombre de séances de radiothérapie"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# Calcul du volume moyen de patiente suivant une RT pondéré par région pour chaque année

df_reg_all <- Hippo %>%
  group_by(region, semestre_incidence) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop")
df_ref_all <- aggregate(total_rt ~ semestre_incidence, df_reg_all, sum)
df_reg_all$hab <- population$hab[match(
  df_reg_all$region,
  population$region,
  nomatch = 1
)]

df_reg_all <- cbind(
  df_reg_all,
  ref_France = (df_reg_all$hab / sum(population$hab)) * 
    df_ref_all$total_rt[match(df_reg_all$semestre_incidence,df_ref_all$semestre_incidence)]
)
df_reg_all <- cbind(
  df_reg_all,
  ref_France_incidence = (df_reg_all$hab / sum(population$hab)) *
    df_ref_all$total_rt[match( df_reg_all$semestre_incidence,df_ref_all$semestre_incidence )]
)


moyenne_2 <- ggplot(df_reg_all, aes(x = semestre_incidence, group = 1)) +
  # Ligne de référence nationale pondérée
  geom_line(
    aes(y = ref_France,color = "Référence nationale attendue",linetype = "Référence nationale attendue"),
    linewidth = 0.8
  ) +
  # Ligne observée dans la région
  geom_line(
    aes(
      y = total_rt,
      color = "Observé en région",
      linetype = "Observé en région"
    ),
    linewidth = 1
  ) +
  geom_point(
    aes(y = total_rt, color = "Observé en région"),
    size = 1.2
  ) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  # Définition manuelle des couleurs
  scale_color_manual(
    name = "Indicateur",
    values = c(
      "Observé en région" = "#c0392b",
      "Référence nationale attendue" = "blue4"
    )
  ) +
  # Définition manuelle du style de ligne (solide vs pointillée)
  scale_linetype_manual(
    name = "Indicateur",
    values = c(
      "Observé en région" = "solid",
      "Référence nationale attendue" = "dashed"
    )
  ) +
  labs(
    title = "Activité par région comparée à la référence nationale pondérée",
    subtitle = "Volumes observés vs volumes théoriques selon le poids démographique régional",
    x = "Période",
    y = "Nombre de patientes"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )


ggsave(
  "rapport_evo_schema/graph/desc/RT_region_comparaison_line.png",
  plot = moyenne_2,
  width = 10,
  height = 8,
  dpi = 300
)

# comparer les actes de RT par région comparées à l'incidence par région déterminée par la chirurgie

moyenne_incidence <- Hippo %>%
  group_by(region, semestre_incidence) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop")

# 2. Total national des patientes traitées par radiothérapie par semestre
df_total_rt_france <- moyenne_incidence %>%
  group_by(semestre_incidence) %>%
  summarise(total_rt_france = sum(total_rt), .groups = "drop")

# 3. Calcul de la part régionale de l'incidence pour chaque semestre
incidence_ponderee <- chir_incidence_reg %>%
  group_by(semestre_incidence) %>%
  mutate(
    # Total de patientes incidentes en France sur le semestre
    total_patientes_france = sum(incidente, na.rm = TRUE),
    # Part théorique revenant à la région
    part_incidence_reg = incidente / total_patientes_france
  ) %>%
  ungroup()

# 4. Jointure et calcul de la référence attendue (ref_France)
moyenne_incidence <- moyenne_incidence %>%
  left_join(
    incidence_ponderee,
    by = c(
      "region" = "region",
      "semestre_incidence" = "semestre_incidence"
    )
  ) %>%
  left_join(
    df_total_rt_france,
    by = "semestre_incidence"
  ) %>%
  mutate(
    # Volume attendu si l'activité suivait exactement la part régionale des patientes incidentes
    ref_France = part_incidence_reg * total_rt_france
  )

moyenne_graph <- ggplot(
  moyenne_incidence,
  aes(x = semestre_incidence, group = 1)
) +
  # Ligne de référence nationale pondérée
  geom_line(
    aes(
      y = ref_France,
      color = "incidence régionale",
      linetype = "incidence régionale"
    ),
    linewidth = 0.8
  ) +
  # Ligne observée dans la région
  geom_line(
    aes(
      y = total_rt,
      color = "Observé en région",
      linetype = "Observé en région"
    ),
    linewidth = 0.7
  ) +
  geom_point(
    aes(y = total_rt, color = "Observé en région"),
    size = 1.2
  ) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  # Définition manuelle des couleurs
  scale_color_manual(
    name = "Indicateur",
    values = c(
      "Observé en région" = "#c0392b",
      "incidence régionale" = "blue4"
    )
  ) +
  # Définition manuelle du style de ligne (solide vs pointillée)
  scale_linetype_manual(
    name = "Indicateur",
    values = c(
      "Observé en région" = "solid",
      "incidence régionale" = "dashed"
    )
  ) +
  labs(
    title = "Activité par région comparée à l'incidence des patientes de l'extraction",
    subtitle = "Volumes observés vs volumes théoriques selon le poids démographique régional",
    x = "Période",
    y = "Nombre de patientes"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )
ggsave(
  "rapport_evo_schema/graph/desc/RT_region_comparaison_line_incidence.png",
  plot = moyenne_graph,
  width = 10,
  height = 8,
  dpi = 300
)




## taille d'établissement----
df_taille_proportions <- Hippo %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(semestre_incidence,taille_centre,GROUPE_NB_RTsein_moyen,name = "nb_patientes") %>%
  # Calcul de la proportion (100% au sein d'une année et d'une taille de centre)
  group_by(semestre_incidence, taille_centre) %>%
  mutate(
    total_annee_taille = sum(nb_patientes),
    proportion = nb_patientes / total_annee_taille
  ) %>%
  ungroup()


bar_evo_taille_etab <- ggplot(
  df_taille_proportions,
  aes(
    x = factor(semestre_incidence),
    y = proportion,
    fill = GROUPE_NB_RTsein_court
  )
) +
  geom_col(position = "fill", width = 0.7, color = "white", linewidth = 0.2) +
  facet_wrap(~taille_centre, ncol = 2) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  scale_fill_manual(values = couleurs_groupes_court) +
  labs(
    title = "Évolution des schémas de radiothérapie selon la taille du centre",
    x = "Semestre d'incidence",
    y = "Proportion des patientes",
    fill = "Schéma de RT"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(
  "rapport_evo_schema/graph/desc/bar_evo_taille_etab.png",
  plot = bar_evo_taille_etab,
  width = 9,
  height = 7,
  dpi = 300
)

# finessGeoDP_2_RT <- Hippo %>% filter(semestre_incidence=="2024-S1") %>% summarise(vol_annuel_centre = first(vol_annuel_centre),.by= finessGeoDP) %>% summary()
# finessGeoDP          vol_annuel_centre
# Length:81          Min.   :  1.0
# Class :character   1st Qu.: 46.0
# Mode  :character   Median : 94.0
#                    Mean   :121.6
#                    3rd Qu.:192.0
#                    Max.   :555.0




## Patientes avec de la chimio pdt la RT ----

# 1. Fenêtre de radiothérapie par patiente (première à dernière séance Z5101)
fenetre_rt <- Hippo_2025 |>
  filter(dp == "Z5101") |>
  group_by(anonyme) |>
  summarise(
    debut_rt = min(date_entree, na.rm = TRUE),
    fin_rt   = max(date_entree, na.rm = TRUE),
    nb_seances_rt = n(),
    .groups = "drop"
  )

# 2. Séances de chimio (Z511) tombant pendant la fenêtre de RT
chimio_pendant_rt <- Hippo_2025 |>
  filter(dp == "Z511") |>
  inner_join(fenetre_rt, by = "anonyme") |>
  filter(date_entree >= debut_rt & date_entree <= fin_rt)

# 3. Liste des patientes concernées + résumé utile
patientes_cibles <- chimio_pendant_rt |>
  group_by(anonyme, debut_rt, fin_rt) |>
  summarise(
    NB_RT_Ksein = first(NB_RT_Ksein),
    semestre_incidence = first(semestre_incidence),
    dp = first(dp),
    dr = first(dr),
    finessGeoDP= first(finessGeoDP),
    categ_pmsi= first(categ_pmsi),
    nb_chimio_pendant_rt = n(),
    dates_chimio = paste(sort(unique(date_entree)), collapse = ", "),
    .groups = "drop"
  ) |> 
  mutate(
    GROUPE_NB_RTsein_moyen = cut(
      NB_RT_Ksein,
      breaks = c(0, 4, 5, 13, 16, 24, 27, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (14-16)",
        "hypo + boost (17-24)",
        "normo (25-27)",
        "normo + boost (28-34)",
        "exceptions (<5,6-13,>34)"
      )
  )
  )

print(patientes_cibles)

chimio_in_rt_bar <- patientes_cibles %>%
  ggplot(aes(
    x = NB_RT_Ksein,
    group = GROUPE_NB_RTsein_moyen,
    fill = GROUPE_NB_RTsein_moyen
  )) +
  geom_bar() +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  labs(
    title = paste0(
      "Nombre de patientes en fonction du nombre de séance de radiothérapie"
    ),
    subtitle = "Patientes avec de la chimio pendant la RT",
    x = "Nombre de séances de radiothérapie par patiente",
    y = "Nombre de patientes",
    fill = "Type de fraction"
  ) +
  theme(
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/chimio_in_rt_bar.png",
  plot = chimio_in_rt_bar,
  width = 10,
  height = 8,
  dpi = 300
)

chimio_in_rt_bar_etab <- patientes_cibles %>%
  ggplot(aes(
    x = NB_RT_Ksein,
    group = categ_pmsi,
    fill = categ_pmsi
  )) +
  geom_bar() +
  facet_wrap(~categ_pmsi, scales = "free_y") +
  labs(
    title = paste0(
      "Nombre de patientes en fonction du nombre de séance de radiothérapie"
    ),
    subtitle = "Patientes incidentes le premier semestre de 2025",
    x = "Nombre de séances de radiothérapie par patiente",
    y = "Nombre de patientes",
    fill = "Type de fraction"
  ) +
  theme(
    legend.position = "bottom"
  )


cc = patientes_cibles |> count(finessGeoDP,categ_pmsi, sort = T)


# 1. Établissements distincts par patiente et par type de traitement

etab_par_patiente <- Hippo_2025 |>
  filter(dp %in% c("Z5101", "Z511"), !is.na(finessGeoDP)) |>
  group_by(anonyme) |>
  summarise(
    finess_rt     = list(sort(unique(finessGeoDP[dp == "Z5101"]))),
    finess_chimio = list(sort(unique(finessGeoDP[dp == "Z511"]))),
    NB_RT_Ksein = first(NB_RT_Ksein),
    nb_chimio     = sum(dp == "Z511"),
    .groups = "drop"
  ) |>
  # Garder uniquement les patientes ayant AU MOINS une RT et AU MOINS une chimio
  filter(NB_RT_Ksein > 0, nb_chimio > 0) |>
  rowwise() |>
  mutate(
    finess_communs       = list(intersect(finess_rt, finess_chimio)),
    nb_communs           = length(finess_communs),
    # Cas A : strictement aucun établissement en commun entre RT et chimio
    aucun_etab_commun    = nb_communs == 0,
    # Cas B : au moins une chimio faite hors des établissements de RT
    chimio_hors_etab_rt  = any(!finess_chimio %in% finess_rt),
    # Mise en forme lisible pour export / inspection
    liste_finess_rt      = paste(finess_rt, collapse = ", "),
    liste_finess_chimio  = paste(finess_chimio, collapse = ", "),
    liste_finess_communs = paste(finess_communs, collapse = ", ")
  ) |>
  ungroup()

# Patientes sans AUCUN établissement commun entre RT et chimio
patientes_etab_differents <- etab_par_patiente |>
  filter(aucun_etab_commun) |>
  select(anonyme, NB_RT_Ksein, nb_chimio, liste_finess_rt, liste_finess_chimio)

print(patientes_etab_differents)


### Heatmap ----
## Heatmap globale 2025
df_reg <- Hippo %>%
  filter(
    annee_incidence == 2025 & GROUPE_NB_RTsein_court != 'trop long (>34'
  ) |>
  group_by(region, GROUPE_NB_RTsein_court, categ_pmsi) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") |>
  complete(
    region,
    GROUPE_NB_RTsein_court,
    categ_pmsi,
    fill = list(total_rt = 0)
  )

df_reg %>%
  pivot_wider(names_from = GROUPE_NB_RTsein_court, values_from = total_rt) %>%
  arrange(desc(across(last_col()))) %>% # Trie par volume de la dernière année
  gt() %>%
  tab_header(
    title = "RT adjuvante du sein en 2025",
    subtitle = "Volumes totaux agrégés par région"
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 0,
    sep_mark = " "
  ) %>%
  data_color(
    columns = where(is.numeric),
    palette = "Blues"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.weight = "bold"
  )


#### heatmap region ----

### heatmap de l'évolution annuelle par région de l'ultra-fractionnement dans le cancer du sein

df_reg %>%
  pivot_wider(names_from = annee_incidence, values_from = total_rt) %>%
  arrange(desc(across(last_col()))) %>% # Trie par volume de la dernière année
  gt() %>%
  tab_header(
    title = "Évolution annuelle des patientes en radiothérapie en ultra-fractions (5-9 séances)",
    subtitle = "Volumes totaux agrégés par région"
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 0,
    sep_mark = " "
  ) %>%
  data_color(
    columns = where(is.numeric),
    palette = "Blues"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.weight = "bold"
  )


### heatmap de l'évolution annuelle par région de l'ultra-fractionnement dans le cancer du sein

df_reg_all %>%
  select(c(region, annee_incidence, total_rt, hab)) %>%
  pivot_wider(names_from = annee_incidence, values_from = total_rt) %>%
  arrange(desc(across(last_col()))) %>% # Trie par volume de la dernière année
  gt() %>%
  tab_header(
    title = "Évolution annuelle du nombre de cancers du sein en radiothérapie en Hôpital",
    subtitle = "Volumes totaux agrégés par région"
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 0,
    sep_mark = " "
  ) %>%
  data_color(
    columns = where(is.numeric),
    palette = "Blues"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.weight = "bold"
  )


# Calcul du % de patientes par région, année et groupe
df_pct <- Hippo %>%
  group_by(region, semestre_incidence, GROUPE_NB_RTsein_court) %>%
  summarise(nb_patientes = n(), .groups = "drop_last") %>%
  # Le groupement actif reste (region, semestre_incidence)
  mutate(
    total_annee_region = sum(nb_patientes),
    pct = (nb_patientes / total_annee_region) * 100
  ) %>%
  ungroup()

tableau_synthese <- df_pct %>%
  # Sélection des colonnes utiles
  select(region, semestre_incidence, GROUPE_NB_RTsein_court, pct) %>%
  # Passage des groupes en colonnes
  pivot_wider(
    names_from = GROUPE_NB_RTsein_court,
    values_from = pct,
    names_prefix = "Groupe_",
    values_fill = 0
  ) %>%
  arrange(region, semestre_incidence)

print(tableau_synthese)

tableau_synthese %>%
  group_by(region) %>%
  gt() %>%
  tab_header(
    title = "Répartition annuelle des patientes par groupe de radiothérapie",
    subtitle = "Pourcentages calculés sur l'effectif total de la région pour chaque année"
  ) %>%
  fmt_number(
    columns = starts_with("Groupe_"),
    decimals = 1,
    pattern = "{x} %"
  ) %>%
  cols_label(
    semestre_incidence = "semestre"
  ) %>%
  tab_options(
    row_group.font.weight = "bold",
    table.font.size = 12
  )


### heatmap taille 
# heatmap de l'évolution annuelle par taille d'hôpital de la rt dans le cancer du sein

df_finessGeoDP_grp <- Hippo %>% # filter(GROUPE_NB_RTsein_court == "hypo modéré") %>%
  select(!total_rt_grp) %>%
  pivot_wider(
    names_from = annee_incidence,
    values_from = total_patientes_grp
  ) %>%
  arrange(desc(across(last_col()))) %>% # Trie par volume de la dernière année
  gt() %>%
  tab_header(
    title = "Évolution annuelle des patientes en radiothérapie en ultra-fractions (sein)",
    subtitle = "Volumes totaux agrégés par groupe d'hôpitaux par taille"
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 0,
    sep_mark = " "
  ) %>%
  data_color(
    columns = where(is.numeric),
    palette = "Blues"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.weight = "bold"
  )






# Les 25 établissement qui ont le plus de patientes au S1 2024
top_25_taille_etab <- Hippo %>% filter(vol_semestre_centre>50 & semestre_incidence == "2024-S2") %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(semestre_incidence, finess,type_etab, name = "nb_patientes") 
  



test <- Hippo %>% select(finess, dep, NB_RT_Ksein, annee_incidence) %>% 
  filter(NB_RT_Ksein <4 & annee_incidence == 2024) %>% 
  summarise(.by = finess, count = sum(NB_RT_Ksein))


# Hôpitaux qui code les séance RT par bloque de séance : une ligne peut donner le nombr entier de séance de RT ou une partie
test <-Hippocampe %>% select(finess, nbSeance, anonyme, NB_RT_Ksein, dp) %>%  
  filter(dp == "Z5101" & nbSeance>1) %>% 
  summarise(.by = anonyme, 
            nbSeance = first(nbSeance),
            finess = first(finess),
            NB_RT_Ksein = first(NB_RT_Ksein)
            ) %>% 
  summarise(.by = finess,
            count = sum(NB_RT_Ksein>0))


test <- Hippocampe %>% select(finess, NB_RT_Ksein, annee_incidence) %>% 
  filter(NB_RT_Ksein <4 & annee_incidence == 2024) %>% 
  summarise(.by = finess, count = sum(NB_RT_Ksein))


# le pic bizarre de 2021 des ESPIC
test <- Hippo %>% filter(type_etab =="ESPIC" &  NB_RT_Ksein <4) %>% count(finess,NB_RT_Ksein)












