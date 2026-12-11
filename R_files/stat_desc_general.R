#REGION ----
# Évolution du nombre de séances de radiothérapie par région

# 1. Agrégation par région, année ET groupe
p <- Hippo %>%
  group_by(region, semestre_incidence, GROUPE_NB_RTsein_court) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  complete(
    region,
    semestre_incidence,
    GROUPE_NB_RTsein_court,
    fill = list(total_rt = 0)
  ) %>%
  ggplot(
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


# Part des schema par région
area_rt_region <- Hippo %>%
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
  ) %>% 
  # graph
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



part_rt_taille_etab <- Hippo %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(semestre_incidence,taille_centre,GROUPE_NB_RTsein_moyen,name = "nb_patientes") %>%
  # Calcul de la proportion (100% au sein d'une année et d'une taille de centre)
  group_by(semestre_incidence, taille_centre) %>%
  mutate(
    total_annee_taille = sum(nb_patientes),
    proportion = nb_patientes / total_annee_taille
  ) %>%
  ungroup() %>%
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

line_rt_taille_etab <- Hippo %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(semestre_incidence,taille_centre,GROUPE_NB_RTsein_court,name = "nb_patientes") %>%
  # Calcul de la proportion 
  group_by(semestre_incidence, taille_centre) %>%
  mutate(
    total_annee_taille = sum(nb_patientes),
    proportion = nb_patientes / total_annee_taille
  ) %>%
  ungroup() |> 
  #graph
  ggplot(
  aes(x = semestre_incidence,y = nb_patientes,color = as.factor(GROUPE_NB_RTsein_court),group = GROUPE_NB_RTsein_court)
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



## par type d'établissement ----

rt_typ_etab <- Hippo %>%
  group_by(categ_pmsi, semestre_incidence, GROUPE_NB_RTsein_court) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, categ_pmsi)
  ) |>
  #graph
  ggplot(
  aes(
    x = semestre_incidence,
    y = total_rt,
    color = GROUPE_NB_RTsein_court,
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

part_rt_categ_pmsi <- Hippo %>%
  group_by(categ_pmsi, semestre_incidence, GROUPE_NB_RTsein_moyen) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence, categ_pmsi)
  ) %>%
  # graph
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



ggsave(
  "rapport_evo_schema/graph/desc/bar_nb_rt.png",
  plot = nb_rt_France,
  width = 7,
  height = 7,
  dpi = 300
)



# Evolution par part du type de RT en France
# cc <- Hippo %>%
#   select(finessGeoDP, dep, NB_RT_Ksein, annee_incidence) %>%
#   filter(NB_RT_Ksein < 4 & annee_incidence == 2024) %>%
#   summarise(.by = finessGeoDP, count = sum(NB_RT_Ksein))
# finessGeoDP sainte cath 840000350
# finessGeoDP 880007059
# finessGeoDP 400780193
#finessGeoDP == "130001647"
type_rt_fr <- Hippo %>%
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
dernier_semestre <- "2025-S1"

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
# Hippo %>%
#   filter(region == "PACA" & annee_incidence == 2024 & NB_RT_Ksein <= 5) %>%
#   summarise(
#     .by = c(finessGeoDP, NB_RT_Ksein),
#     nb_patiente = sum(anonyme != "cc")
#   )




## Par type de technique de RT----

tech_rt_line <- Hippo %>%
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
  ) |>  ggplot(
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


tech_rt_reg_line <- Hippo %>%
  group_by(tech_RT, semestre_incidence, region) %>%
  summarise(total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE), .groups = "drop") %>%
  complete(tech_RT, semestre_incidence, region, fill = list(total_rt = 0)) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie", "Autre / Non spécifique", "Non classé")
  ) |>  ggplot(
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


area_tech_rt_region <- Hippo %>%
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
  ) %>%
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


area_tech_rt_fr <- Hippo %>%
  summarise(
    total_rt = sum(NB_RT_Ksein > 0, na.rm = TRUE),
    .by = c(semestre_incidence, tech_RT)
  ) %>%
  complete( semestre_incidence, tech_RT, fill = list(total_rt = 0)) %>%
  mutate(
    pourcent = total_rt / sum(total_rt),
    .by = c(semestre_incidence)
  ) %>%
  filter_out(
    tech_RT %in% c("Curiethérapie",  "Non classé")
  ) %>%
  ggplot(aes(
    x = semestre_incidence,
    y = pourcent,
    fill = tech_RT,
    group = tech_RT
  )) + 
  # Ligne propre à la région
  geom_area(color = "black", linewidth = 0.2) +
  # facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 2)]) +
  scale_fill_manual(values = couleur_tech_rt) +
  labs(
    title = "Evolution de la technique utilisé en radiothérapie dans le cancer du sein",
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
  "rapport_evo_schema/graph/desc/area_tech_rt_fr.png",
  plot = area_tech_rt_fr,
  width = 9,
  height = 10,
  dpi = 300
)



area_tech_rt_etab <- Hippo %>%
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
  ) %>%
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



