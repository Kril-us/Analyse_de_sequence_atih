# cancero_A2 -> traitement rt
# CANCERO_A4 -> nb de séjour en mco pour cancer
# A14 - A15 - B15
# FI -> finess geo ?
# A14 -> compte le nb de traitment de RT externe
# A15 ou B15 compte le nb de séance de rt interne

SAE_2024 <- read.csv("Data/CANCERO_2024.csv", sep = ";") |>
  select(
    AN,
    CANCERO_A4,
    CANCERO_A2,
    CANCERO_A14,
    CANCERO_A15,
    CANCERO_A12,
    CANCERO_D19,
    CANCERO_E19,
    FI,
    FI_EJ
  ) |>
  filter(CANCERO_A2 == 1 & CANCERO_A14 > 0) |>
  rename(
    annee = AN,
    nb_rtpeute = CANCERO_D19,
    nb_rtpeute_liberal = CANCERO_E19,
    nb_accelerateur = CANCERO_A12,
    nb_seance_rt = CANCERO_A15,
    nb_traitement_rt = CANCERO_A14,
    nb_sejour_cancer = CANCERO_A4,
    Etab_RT = CANCERO_A2
  ) |>
  mutate(
    nb_rtpeute = replace_na(nb_rtpeute, 0),
    nb_rtpeute_liberal = replace_na(nb_rtpeute_liberal, 0)
  )


extraction_SAE = function(
  file = "Data/CANCERO_2025r.csv", 
  sep = ";"
  # select = c(CANCERO_A4,CANCERO_A2, CANCERO_A14,CANCERO_A15,CANCERO_A12,CANCERO_D19,CANCERO_E19,FI,FI_EJ),
  # rename = c(nb_sejour_cancer, Etab_RT, nb_traitement_rt,nb_seance_rt,nb_accelerateur,nb_rtpeute,nb_rtpeute_liberal),
  # filtre = 
  ){
  SAE = read.csv(file, sep = sep) |>
  select(
    AN,
    CANCERO_A4,
    CANCERO_A2,
    CANCERO_A14,
    CANCERO_A15,
    CANCERO_A12,
    CANCERO_D19,
    CANCERO_E19,
    FI,
    FI_EJ
  ) |>
  filter(CANCERO_A2 == 1 & CANCERO_A14 > 0) |>
  rename(
    annee = AN,
    nb_rtpeute = CANCERO_D19,
    nb_rtpeute_liberal = CANCERO_E19,
    nb_accelerateur = CANCERO_A12,
    nb_seance_rt = CANCERO_A15,
    nb_traitement_rt = CANCERO_A14,
    nb_sejour_cancer = CANCERO_A4,
    Etab_RT = CANCERO_A2
   ) |>
  mutate(
    nb_rtpeute = replace_na(nb_rtpeute, 0),
    nb_rtpeute_liberal = replace_na(nb_rtpeute_liberal, 0)
  )
  }

SAE_2025 = extraction_SAE(file = "Data/CANCERO_2025r.csv")

SAE_2024 = extraction_SAE(file = "Data/CANCERO_2024.csv")

SAE_2023 = extraction_SAE(file = "Data/CANCERO_2023r.csv")

SAE_2022 = extraction_SAE(file = "Data/CANCERO_2022r.csv")

SAE_2021 = extraction_SAE(file = "Data/CANCERO_2021r.csv")

SAE_2020 = extraction_SAE(file = "Data/CANCERO_2020r.csv")

SAE_2019 = extraction_SAE(file = "Data/CANCERO_2019r.csv")

SAE_2018 = extraction_SAE(file = "Data/CANCERO_2018r.csv")

SAE_18_25 = bind_rows(SAE_2018,SAE_2019,SAE_2020,SAE_2021,SAE_2022,SAE_2023,SAE_2024,SAE_2025)

write.csv(SAE_18_25, "Data/SAE_18_25.csv")



Finess <- read.csv2(
  "Data/finess.csv",
  header = FALSE, # Indique qu'il n'y a pas le nom des colonnes
  skip = 1, # Ignore la 1ère ligne de métadonnées
  stringsAsFactors = FALSE
) |>
  slice(1:102940) |>
  select(V2, V14, V20, V21, V19) |>
  rename(
    finessgeo = V2,
    dep = V14,
    type_etab_long = V20,
    categ_geo = V21,
    categ_detail_geo = V19
  )


SAE_finess <- SAE_18_25 |>
  merge(Finess, by.x = "FI", by.y = "finessgeo", ) |>
  mutate(
    categ_pmsi = case_when(
      categ_geo == 1104 ~ "CLCC",
      categ_detail_geo %in% c("292", "355") ~ "CH",
      categ_detail_geo == "101" ~ "CHR/U",
      categ_detail_geo %in%
        c("129", "365", "695", "696", "697", "698", "699") ~ "PSPH/EBNL"
      #      categ_detail_geo %in% c("129","365") ~ "privé",
    ),
    public_prive = if_else(
      categ_detail_geo %in% c("129", "365", "695", "696", "697", "698", "699"),
      "privé",
      "public"
    )
  ) |>
  mutate(
    region_ancienne = ref_table_ancienne$ind[match(
      dep,
      ref_table_ancienne$values
    )],
    region_ancienne = if_else(
      dep %in% c("9A", "9B", "9D"),
      "DROM_COM",
      region_ancienne
    )
  )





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
ggplot(part_public_long, aes(x = annee, y = valeur, color = indicateur)) +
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
    x = "Année",
    y = "Part du public",
    color = "Indicateur"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1) # Incline les années si elles se chevauchent
  )


SAE_part_public <- ggplot(part_public, aes(x = annee)) +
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
  width = 12,
  height = 10,
  dpi = 300
)
