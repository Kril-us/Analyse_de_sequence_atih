#REGION ----
# Évolution du nombre de séances de radiothérapie par région

# 1. Agrégation par région, année ET groupe
df_reg_grp <- Hippo %>%
  group_by(region, semestre_incidence, GROUPE_NB_RTsein_court) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  complete(
    region,
    semestre_incidence,
    GROUPE_NB_RTsein_court,
    fill = list(total_rt = 0)
  ) %>%
  filter_out(GROUPE_NB_RTsein_court == "trop long (>34)")


p <- ggplot(
  df_reg_grp,
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(GROUPE_NB_RTsein_court),
    group = GROUPE_NB_RTsein_court
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  #  scale_color_brewer(palette = "Set1") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_color_manual(values = couleurs_groupes_court) +
  labs(
    title = "Évolution des schémas de radiothérapie par région et par type de fraction",
    subtitle = "Les traitements de plus de 34 RT ne sont pas comptés (<1%)",
    x = "Semestre",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/RT_region_line.png",
  plot = p,
  width = 10,
  height = 12,
  dpi = 300
)


# Dataframe avec seulement les patientes avec un nombre de RT correspondant à de l'ultra-fractionnement
df_reg <- Hippo %>%
  group_by(region, semestre_incidence) %>%
  summarise(
    total_rt = sum(NB_RT_Ksein < 10 & NB_RT_Ksein > 4, na.rm = TRUE),
    .groups = "drop"
  )


ggplot(df_reg, aes(x = semestre_incidence, y = total_rt)) +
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


ggplot(df_reg_nb_rt, aes(x = semestre_incidence, y = total_rt)) +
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
    df_ref_all$total_rt[match(
      df_reg_all$semestre_incidence,
      df_ref_all$semestre_incidence
    )]
)
df_reg_all <- cbind(
  df_reg_all,
  ref_France_incidence = (df_reg_all$hab / sum(population$hab)) *
    df_ref_all$total_rt[match(
      df_reg_all$semestre_incidence,
      df_ref_all$semestre_incidence
    )]
)


moyenne_2 <- ggplot(df_reg_all, aes(x = semestre_incidence, group = 1)) +
  # Ligne de référence nationale pondérée
  geom_line(
    aes(
      y = ref_France,
      color = "Référence nationale attendue",
      linetype = "Référence nationale attendue"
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
      "region" = "region_patiente",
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


# patientes RT adjuvante vs patientes avec une chirurgie
moyenne_chir <- Hippo %>%
  group_by(region_ancienne, semestre_incidence) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop")

chir_incidence_reg_join <- moyenne_chir %>%
  left_join(
    chir_incidence_reg,
    by = c(
      "region_ancienne" = "region_ancienne",
      "semestre_incidence" = "semestre_incidence"
    )
  ) |>
  mutate(
    coeff_reg = round(100 * sum(max(total_rt), na.rm = TRUE) / sum(max(incidente), na.rm = TRUE), 0),
    region_titre = paste0(region_ancienne, " (", coeff_reg, "%)"),
    .by = region_ancienne
  )


# Ratio d'échelle pour normaliser l'amplitude des deux séries
coeff <- max(chir_incidence_reg_join$total_rt, na.rm = TRUE) /
  max(chir_incidence_reg_join$incidente, na.rm = TRUE)






adju_vs_chir <- ggplot(chir_incidence_reg_join, aes(x = semestre_incidence)) +
  geom_line(aes(y = total_rt, group = 1), color = "#005b96", linewidth = 0.8) +
  geom_point(aes(y = total_rt, group = 1), color = "#005b96", size = 1) +

  # Série 2 : Patientes (multipliées par le coeff pour correspondre à l'échelle de gauche)
  geom_line(
    aes(y = incidente * coeff, group = 1),
    color = "#d95f02",
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  geom_point(
    aes(y = incidente * coeff, group = 1),
    color = "#d95f02",
    size = 1
  ) +

  facet_wrap(~region_titre, scales = "free_y") +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +

  scale_y_continuous(
    name = "Patientes avec de la RT adjuvante",
    labels = label_number(big.mark = " "),
    sec.axis = sec_axis(
      transform = ~ . / coeff,
      name = "Patiente avec une chirurgie d'exérèse du sein",
      labels = label_number(big.mark = " ")
    )
  ) +
  labs(
    title = "Offre de radiothérapie dans les établissements publics ou d'intérêt collectif après une chirurgie d'exérèse",
    subtitle = paste0("Fait avec les anciennes régions, \n les proportions sont celle du dernier semestre et à comprendre de manière comparative par rapport aux autres régions. \n Une part nationale de ",round(coeff*100,0),"%"),
    x = "Semestre"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    # Coloration coordonnée des axes pour faciliter la lecture visuelle
    axis.title.y.left = element_text(color = "#005b96", face = "bold"),
    axis.text.y.left = element_text(color = "#005b96"),
    axis.title.y.right = element_text(color = "#d95f02", face = "bold"),
    axis.text.y.right = element_text(color = "#d95f02")
  )
ggsave(
  "rapport_evo_schema/graph/desc/adju_vs_chir.png",
  plot = adju_vs_chir,
  width = 13,
  height = 10.5,
  dpi = 300
)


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


## heatmap region ----

### heatmap de l'évolution annuelle par région de l'ultra-fractionnement dans le cancer du sein

df_reg %>%
  pivot_wider(names_from = semestre_incidence, values_from = total_rt) %>%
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


type_rt_region <- Hippo %>%
  summarise(
    total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE),
    .by = c(semestre_incidence, GROUPE_NB_RTsein_moyen, region)
  ) %>%
  complete(
    region,
    semestre_incidence,
    GROUPE_NB_RTsein_moyen,
    fill = list(total_rt = 0)
  ) %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, region)
  )

area_rt_region <- type_rt_region %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = GROUPE_NB_RTsein_moyen,
    group = GROUPE_NB_RTsein_moyen
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  labs(
    title = "Evolution du type de fraction utilisé en radiothérapie dans le cancer du sein",
    subtitle = "Par région",
    x = "Semestre",
    y = "Pourcentage de patientes",
    fill = "Type de fraction"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(
  "rapport_evo_schema/graph/desc/area_rt_region.png",
  plot = area_rt_region,
  width = 12,
  height = 10,
  dpi = 300
)


# STAT DESC PAR ETABLISSEMENT ----

## par taille d'etablissement ----

# La taille d'un centre (petit, moyen gros) sont faites d'après les tailles d'un centre de RT en général rapporté
# à 30% pour avoir approximativement la proportion de RT de cancer du sein

df_taille_proportions <- Hippo %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(
    semestre_incidence,
    taille_centre,
    GROUPE_NB_RTsein_moyen,
    name = "nb_patientes"
  ) %>%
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

part_rt_taille_etab <- df_taille_proportions %>%
  ggplot(aes(
    x = semestre_incidence,
    y = proportion,
    fill = GROUPE_NB_RTsein_moyen,
    group = GROUPE_NB_RTsein_moyen
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  facet_wrap(~taille_centre, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  labs(
    title = "Evolution du schéma de RT en fonction de la volumétrie de l'établissement",
    x = "Semestre",
    y = "Pourcentage de patientes",
    fill = "Type de fraction"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/part_rt_taille_etab.png",
  plot = part_rt_taille_etab,
  width = 9,
  height = 5,
  dpi = 300
)


# line plot de l'évolution des types de schémas de RT

line_rt_taille_etab <- ggplot(
  df_taille_proportions,
  aes(
    x = semestre_incidence,
    y = nb_patientes,
    color = as.factor(GROUPE_NB_RTsein_court),
    group = GROUPE_NB_RTsein_court
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_wrap(~taille_centre, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  #  scale_color_brewer(palette = "Set1") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_color_manual(values = couleurs_groupes_court) +
  labs(
    title = "Évolution des schémas de radiothérapie par région et par type de fraction",
    x = "Semestre",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/line_rt_taille_etab.png",
  plot = line_rt_taille_etab,
  width = 9,
  height = 7.5,
  dpi = 300
)


### heatmap taille ----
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


## par type d'établissement ----

df_typ_etab <- Hippo %>%
  group_by(categ_pmsi, semestre_incidence, GROUPE_NB_RTsein_moyen) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, categ_pmsi)
  )

rt_typ_etab <- ggplot(
  df_typ_etab,
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(GROUPE_NB_RTsein_court),
    group = GROUPE_NB_RTsein_court
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_wrap(~categ_pmsi, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  scale_color_manual(values = couleurs_groupes_court) +
  labs(
    title = "Évolution des schémas de radiothérapie par type d'hôpital'",
    x = "Année",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/rt_typ_etab.png",
  plot = rt_typ_etab,
  width = 8,
  height = 4,
  dpi = 300
)


# Evolution du taux de pratique de RT par type d'etab

part_rt_categ_pmsi <- df_typ_etab %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = GROUPE_NB_RTsein_moyen,
    group = GROUPE_NB_RTsein_moyen
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  # scale_color_brewer(palette = "Dark2") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_fill_manual(values = couleurs_groupes_moyen) +
  facet_wrap(~categ_pmsi, scales = "free_y") +
  labs(
    title = "Nombre de séances de radiothérapie par échelle d'établissement",
    subtitle = "Le nombre de patientes passées en RT définie la taille de l'etablissement",
    x = "Année",
    y = "Nombre de patientes",
    fill = "Type de fraction"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/part_rt_type_etab.png",
  plot = part_rt_categ_pmsi,
  width = 7,
  height = 8,
  dpi = 300
)


# desc_region <- function(df = Hippo,
#                         region = c("Auvergne_Rhone_Alpes", "Bourgogne_Franche_Comte", "Bretagne","Centre_Val_Loire",
#                                    "Corse", "Grand_Est", "Hauts_de_France", "Ile_de_France", "Normandie","Nouvelle_Aquitaine",
#                                    "Occitanie", "Pays_Loire", "PACA","DROM_COM"),
#                         year = c(2018, 2024)
#                           ){
#   res <- filter(Hippo,dep %in% as.vector(regions_departements[[{{region}}]]) & annee_incidence %in% c(2018,2024))
#
#   nb_rt_region <- ggplot(data = res, aes(x = NB_RT_Ksein, group = annee_incidence, fill = annee_incidence)) + geom_bar()  +
#     labs(title = paste0("stat desc nb de rt"))
#   print(nb_rt_region)
# }
# desc_region(Hippo, 1)

## Stat desc France ----

Hippo %>%
  summarise(,
    ultra_18 = 100 *
      sum(NB_RT_Ksein < 14 & annee_incidence == 2018) /
      sum(annee_incidence == 2018),
    ultra_24 = 100 *
      sum(NB_RT_Ksein < 14 & annee_incidence == 2024) /
      sum(annee_incidence == 2024),
    evolution_18_24 = ultra_24 / ultra_18
  )


# Trend globale du nombre de RT en France
df_reg_nb_rt_France <- Hippo %>%
  group_by(semestre_incidence) %>%
  summarise(
    total_rt = sum(NB_RT_Ksein, na.rm = TRUE),
    total_patiente = sum(NB_RT_Ksein > 0, na.rm = TRUE),
    .groups = "drop"
  )

# Ratio d'échelle pour normaliser l'amplitude des deux séries
coeff <- max(df_reg_nb_rt_France$total_rt, na.rm = TRUE) /
  max(df_reg_nb_rt_France$total_patiente, na.rm = TRUE)

trend_rt_france <- ggplot(df_reg_nb_rt_France, aes(x = semestre_incidence)) +
  geom_line(aes(y = total_rt, group = 1), color = "#005b96", linewidth = 1.2) +
  geom_point(aes(y = total_rt, group = 1), color = "#005b96", size = 2.5) +

  # Série 2 : Patientes (multipliées par le coeff pour correspondre à l'échelle de gauche)
  geom_line(
    aes(y = total_patiente * coeff, group = 1),
    color = "#d95f02",
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  geom_point(
    aes(y = total_patiente * coeff, group = 1),
    color = "#d95f02",
    size = 2.5
  ) +

  scale_y_continuous(
    name = "Nombre de séances de radiothérapie",
    labels = label_number(big.mark = " "),
    sec.axis = sec_axis(
      transform = ~ . / coeff,
      name = "Nombre de patientes",
      labels = label_number(big.mark = " ")
    )
  ) +
  labs(
    title = "Évolution de la radiothérapie et du nombre de patientes",
    subtitle = "France",
    x = "Année"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    # Coloration coordonnée des axes pour faciliter la lecture visuelle
    axis.title.y.left = element_text(color = "#005b96", face = "bold"),
    axis.text.y.left = element_text(color = "#005b96"),
    axis.title.y.right = element_text(color = "#d95f02", face = "bold"),
    axis.text.y.right = element_text(color = "#d95f02")
  )
ggsave(
  "rapport_evo_schema/graph/desc/trend_rt_france.png",
  plot = trend_rt_france,
  width = 6,
  height = 5,
  dpi = 300
)


### nb rt France ----

nb_rt_France <- Hippo %>%
  filter(NB_RT_Ksein < 40 & semestre_incidence %in% c("2018-S1", "2025-S1")) %>% #filter(finessGeoDP == "970408589") |>
  ggplot(aes(
    x = NB_RT_Ksein,
    group = GROUPE_NB_RTsein_moyen,
    fill = GROUPE_NB_RTsein_moyen
  )) +
  geom_bar() +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  facet_wrap(~semestre_incidence, scales = "free_y") +
  labs(
    title = paste0(
      "Nombre de patientes en fonction du nombre de séance de radiothérapie"
    ),
    subtitle = "Patientes incidentes le premier semestre de 2018 et de 2025",
    x = "Nombre de séances de radiothérapie par patiente",
    y = "Nombre de patientes",
    fill = "Type de fraction"
  ) +
  theme(
    legend.position = "bottom"
  )

print(nb_rt_France)


ggsave(
  "rapport_evo_schema/graph/desc/bar_nb_rt.png",
  plot = nb_rt_France,
  width = 7,
  height = 7,
  dpi = 300
)


# 1. Agrégation par année ET groupe
df_g_grp <- Hippo %>%
  group_by(semestre_incidence, GROUPE_NB_RTsein_moyen) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop")


trend_g_type_rt <- ggplot(
  df_g_grp,
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(GROUPE_NB_RTsein_moyen),
    group = GROUPE_NB_RTsein_moyen
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  scale_color_brewer(palette = "Set1") + # Palette contrastée (ou "Dark2", "Viridis")
  labs(
    title = "Évolution des schémas de radiothérapie par type de fraction",
    x = "Année",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )


# Evolution par part du type de RT en France
cc <- Hippo %>%
  select(finessGeoDP, dep, NB_RT_Ksein, annee_incidence) %>%
  filter(NB_RT_Ksein < 4 & annee_incidence == 2024) %>%
  summarise(.by = finessGeoDP, count = sum(NB_RT_Ksein))
# finessGeoDP sainte cath 840000350
# finessGeoDP 880007059
# finessGeoDP 400780193
type_rt_fr <- Hippo %>%
  # filter(finessGeoDP == "130001647") %>%
  group_by(semestre_incidence, GROUPE_NB_RTsein_moyen) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence)
  ) %>%
  complete(
    semestre_incidence,
    GROUPE_NB_RTsein_moyen,
    fill = list(total_rt = 0, pourcent = 0)
  )

# rajout des pourcentage de chaque schema en 2025
dernier_semestre <- max(type_rt_fr$semestre_incidence)

labels_df <- type_rt_fr %>%
  filter(semestre_incidence == dernier_semestre) %>%
  # Respecte l'ordre d'empilement par défaut de ggplot2
  arrange(desc(GROUPE_NB_RTsein_moyen)) %>%
  mutate(
    # Position au centre de chaque tranche empilée
    y_pos = cumsum(pourcent) - (pourcent / 2),
    label_txt = percent(pourcent, accuracy = 0.1)
  )


part_rt_fr <- type_rt_fr %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = GROUPE_NB_RTsein_moyen,
    group = GROUPE_NB_RTsein_moyen
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  geom_text(
    data = labels_df,
    aes(x = semestre_incidence, y = y_pos, label = label_txt),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  # Permet d'écrire en dehors des limites d'axes sans tronquer le texte
  coord_cartesian(clip = "off") +
  labs(
    title = "Evolution du type de fraction utilisé en radiothérapie dans le cancer du sein",
    subtitle = "France",
    x = "Semestre",
    y = "Pourcentage de patientes",
    fill = "Type de fraction"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    # Marge à droite pour laisser respirer les étiquettes de pourcentage
    plot.margin = margin(t = 10, r = 0, b = 10, l = 10)
  )


ggsave(
  "rapport_evo_schema/graph/desc/evo_type_rt_fr.png",
  plot = part_rt_fr,
  width = 8,
  height = 6,
  dpi = 300
)


# zoom PACA ----
Hippo %>%
  filter(region == "PACA" & annee_incidence == 2024 & NB_RT_Ksein <= 5) %>%
  summarise(
    .by = c(finessGeoDP, NB_RT_Ksein),
    nb_patiente = sum(anonyme != "cc")
  )


## Par type de technique de RT----

df_tech <- Hippo %>%
  group_by(tech_RT, semestre_incidence, GROUPE_NB_RTsein_court) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  complete(
    tech_RT,
    semestre_incidence,
    GROUPE_NB_RTsein_court,
    fill = list(total_rt = 0)
  ) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie", "Autre / Non spécifique", "Non classé")
  )


tech_rt_line <- ggplot(
  df_tech,
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(GROUPE_NB_RTsein_court),
    group = GROUPE_NB_RTsein_court
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_wrap(~tech_RT, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  #  scale_color_brewer(palette = "Set1") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_color_manual(values = couleurs_groupes_court) +
  labs(
    title = "Évolution des schémas de radiothérapie par technique et par type de fraction",
    x = "Semestre",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/tech_rt_line.png",
  plot = tech_rt_line,
  width = 8,
  height = 4,
  dpi = 300
)


df_tech_reg <- Hippo %>%
  group_by(tech_RT, semestre_incidence, region) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  complete(tech_RT, semestre_incidence, region, fill = list(total_rt = 0)) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie", "Autre / Non spécifique", "Non classé")
  )


tech_rt_reg_line <- ggplot(
  df_tech_reg,
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(tech_RT),
    group = tech_RT
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  # scale_color_brewer(palette = "Dark2") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_color_manual(values = couleur_tech_rt) +
  labs(
    title = "Évolution des schémas de radiothérapie par technique et par région",
    x = "Semestre",
    y = "Nombre de patientes",
    color = "technique de RT"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/tech_rt_reg_line.png",
  plot = tech_rt_reg_line,
  width = 10,
  height = 12,
  dpi = 300
)


tech_rt_region_area <- Hippo %>%
  summarise(
    total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE),
    .by = c(semestre_incidence, tech_RT, region)
  ) %>%
  complete(region, semestre_incidence, tech_RT, fill = list(total_rt = 0)) %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, region)
  ) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie",  "Non classé")
  )

area_tech_rt_region <- tech_rt_region_area %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = tech_RT,
    group = tech_RT
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  scale_fill_manual(values = couleur_tech_rt) +
  labs(
    title = "Evolution de la technique utilisé en radiothérapie dans le cancer du sein",
    subtitle = "Par type d'établissement",
    x = "Semestre",
    y = "Pourcentage de patientes",
    fill = "Type de technique"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(
  "rapport_evo_schema/graph/desc/area_tech_rt_region.png",
  plot = area_tech_rt_region,
  width = 12,
  height = 10,
  dpi = 300
)




tech_rt_etab_area <- Hippo %>%
  summarise(
    total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE),
    .by = c(semestre_incidence, tech_RT, categ_pmsi)
  ) %>%
  complete(categ_pmsi, semestre_incidence, tech_RT, fill = list(total_rt = 0)) %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, categ_pmsi)
  ) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie", "Non classé")
  )

area_tech_rt_etab <- tech_rt_etab_area %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = tech_RT,
    group = tech_RT
  )) +
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  facet_wrap(~categ_pmsi, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  scale_fill_manual(values = couleur_tech_rt) +
  labs(
    title = "Evolution de la technique utilisé en radiothérapie dans le cancer du sein",
    subtitle = "Par région",
    x = "Semestre",
    y = "Pourcentage de patientes",
    fill = "Type de technique"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/area_tech_rt_etab.png",
  plot = area_tech_rt_etab,
  width = 9,
  height = 10,
  dpi = 300
)

## Temps de trajet ----

tps_trajet_minute = Hippo |>
  filter(tps_min < 200) |>
  ggplot(aes(x = tps_min)) +
  geom_histogram(binwidth = 1)

ggsave(
  "rapport_evo_schema/graph/desc/tps_trajet_minute.png",
  plot = tps_trajet_minute,
  width = 9,
  height = 10,
  dpi = 300
)

## Age ----

Age = Hippo |>
  ggplot(aes(x = age)) +
  geom_histogram(binwidth = 1)

ggsave(
  "rapport_evo_schema/graph/desc/age_plot.png",
  plot = Age,
  width = 9,
  height = 10,
  dpi = 300
)

## Distance de trajet ----

tps_trajet_km = Hippo |>
  # filter(distance < 200) |>
  ggplot(aes(x = distance)) +
  geom_histogram(binwidth = 1)

ggsave(
  "rapport_evo_schema/graph/desc/tps_trajet_km.png",
  plot = tps_trajet_km,
  width = 9,
  height = 10,
  dpi = 300
)


## cluster avec chimio pendant la RT



## RT spéciales ----

prt = Hippo_2025 |> filter(ghm2 == "28Z11Z") |> count(dr,sort = T)

nb_rt_France <- Hippo %>% filter(ghm2 == "28Z11Z") |> 
  ggplot(aes(
    x = NB_RT_Ksein,
    group = GROUPE_NB_RTsein_moyen,
    fill = GROUPE_NB_RTsein_moyen
  )) +
  geom_bar() +
  scale_fill_manual(values = couleurs_groupes_moyen) +
  facet_wrap(~semestre_incidence, scales = "free_y") +
  labs(
    title = "Nombre de patientes en fonction du nombre de séance de radiothérapie",
    subtitle = "Patientes avec une technique de RT spéciale",
    x = "Nombre de séances de radiothérapie par patiente",
    y = "Nombre de patientes",
    fill = "Type de fraction"
  ) +
  theme(
    legend.position = "bottom"
  )




tech_speciales_line <- Hippo %>% filter(ghm2 == "28Z11Z") |> 
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE),.by= c(semestre_incidence, GROUPE_NB_RTsein_moyen)) |> 
  complete(
    semestre_incidence,
    GROUPE_NB_RTsein_moyen,
    fill = list(total_rt = 0)
  ) %>%
  ggplot(
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = as.factor(GROUPE_NB_RTsein_moyen),
    group = GROUPE_NB_RTsein_moyen
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.3) +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  #  scale_color_brewer(palette = "Set1") + # Palette contrastée (ou "Dark2", "Viridis")
  scale_color_manual(values = couleurs_groupes_moyen) +
  labs(
    title = "Évolution des schémas de radiothérapie par région et par type de fraction",
    subtitle = "Les traitements de plus de 34 RT ne sont pas comptés (<1%)",
    x = "Semestre",
    y = "Nombre de patientes",
    color = "Groupe de fraction"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

ggsave(
  "rapport_evo_schema/graph/desc/tech_speciales_line.png",
  plot = tech_speciales_line,
  width = 10,
  height = 8,
  dpi = 300
)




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


## indice d'accès à la RT dans le public et/ou le privé




## Curage ----

Hippo |> filter(annee_incidence == 2018) |> count(curage)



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
    tps_min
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
      tps_min       ~ "Temps de trajet (min), médiane (IQR)"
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
      taille_centre ~ "Volume d'activité du centre",
      tps_min       ~ "Médiane du temps de trajet"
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




#####################################################
####################### SAE #########################
#####################################################



part_public <- SAE_finess |>
  summarise(
    part_rt_public = sum(nb_seance_rt[public_prive == "public"]) /sum(nb_seance_rt),
    part_traitement_public = sum(nb_traitement_rt[public_prive == "public"]) / sum(nb_traitement_rt),
    part_rtpeute_public = sum(nb_rtpeute)/sum(nb_rtpeute_liberal + nb_rtpeute),
    .by = c(region_ancienne,annee)
  )



# 1. Passage au format long
part_public_long <- part_public |>
  pivot_longer(
    cols = starts_with("part_"), # ou c(part_rt_public, part_traitement_public, part_rtpeute_public)
    names_to = "indicateur",
    values_to = "valeur"
  )

# 2. Création du graphique
SAE_part_publique = ggplot(part_public_long, aes(x = annee, y = valeur, color = indicateur)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) + # Optionnel : ajoute des points sur les années pour plus de lisibilité
  facet_wrap(~ region_ancienne) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + # Met l'axe y en pourcentage
  scale_color_manual(
    values = c("#1f77b4", "#ff7f0e", "#2ca02c"), # Couleurs personnalisées (optionnel)
    labels = c(
      "part_rt_public" = "Séances RT",
      "part_rtpeute_public" = "Radiothérapeutes",
      "part_traitement_public" = "Traitements"
    )
  ) +
  labs(
    title = "Évolution de la part du secteur public par région",
    subtitle = "Le nombre de radiothérapeute est en équivalent temps plein dans le publique",
    x = "Année",
    y = "Part du public",
    color = "Indicateur"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1) # Incline les années si elles se chevauchent
  )



ggsave(
  "rapport_evo_schema/graph/desc/SAE_part_publique.png",
  plot = SAE_part_publique,
  width = 12,
  height = 10,
  dpi = 300
)


part_public_fr <- SAE_finess |>
  summarise(
    part_rt_public = sum(nb_seance_rt[public_prive == "public"]) /sum(nb_seance_rt),
    part_traitement_public = sum(nb_traitement_rt[public_prive == "public"]) / sum(nb_traitement_rt),
    part_rtpeute_public = sum(nb_rtpeute)/sum(nb_rtpeute_liberal + nb_rtpeute),
    .by = c(annee)
  )

# 1. Passage au format long
part_public_fr_long <- part_public_fr |>
  pivot_longer(
    cols = starts_with("part_"), # ou c(part_rt_public, part_traitement_public, part_rtpeute_public)
    names_to = "indicateur",
    values_to = "valeur"
  )

# 2. Création du graphique
SAE_part_publique_fr = ggplot(part_public_long, aes(x = annee, y = valeur, color = indicateur)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) + 
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + # Met l'axe y en pourcentage
  scale_color_manual(
    values = c("#1f77b4", "#ff7f0e", "#2ca02c"), # Couleurs personnalisées (optionnel)
    labels = c(
      "part_rt_public" = "Séances RT",
      "part_rtpeute_public" = "Radiothérapeutes",
      "part_traitement_public" = "Traitements"
    )
  ) +
  labs(
    title = "Évolution de la part du secteur public en France",
    subtitle = "Le nombre de radiothérapeute est en équivalent temps plein dans le publique",
    x = "Année",
    y = "Part du public",
    color = "Indicateur"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1) # Incline les années si elles se chevauchent
  )



ggsave(
  "rapport_evo_schema/graph/desc/SAE_part_publique_fr.png",
  plot = SAE_part_publique_fr,
  width = 12,
  height = 10,
  dpi = 300
)







#  Jointure avec les polygones spatiaux
# Attention : il manque les drom com
map_data <- regions_sf |>
  left_join(donnees_carte, by = c("nom" = "region_ancienne"))

# 5. Création de la palette de couleurs (type YlOrRd)
pal <- colorNumeric(
  palette = "YlOrRd", 
  domain = map_data$densite_rt,
  na.color = "transparent"
)

# 6. Préparation du texte de l'infobulle (survol de la souris)
labels <- sprintf(
  "<strong>Région : %s</strong><br/>Densité : %g pour 100 000 femmes<br/>Effectif : %g radiothérapeutes",
  map_data$nom, 
  round(map_data$densite_rt, 2),
  map_data$nb_rtpeute
) |> lapply(htmltools::HTML)

# 7. Affichage de la carte interactive
leaflet(map_data) |>
  addProviderTiles(providers$CartoDB.Positron) |> # Fond de carte clair et épuré
  addPolygons(
    fillColor = ~pal(densite_rt),
    weight = 1,
    opacity = 1,
    color = "white", # Bordures blanches entre les régions
    fillOpacity = 0.8,
    highlightOptions = highlightOptions(
      weight = 3,
      color = "#666",
      fillOpacity = 1,
      bringToFront = TRUE
    ),
    label = labels,
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "3px 8px"),
      textsize = "14px",
      direction = "auto"
    )
  ) |>
  addLegend(
    pal = pal, 
    values = ~densite_rt, 
    opacity = 0.8, 
    title = "Radiothérapeutes<br>pour 100k femmes",
    position = "bottomright"
  )
