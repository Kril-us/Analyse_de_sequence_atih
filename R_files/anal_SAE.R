# cancero_A2 -> traitement rt
# CANCERO_A4 -> nb de séjour en mco pour cancer
# A14 - A15 - B15
# FI -> finess geo ?
# A14 -> compte le nb de traitment de RT externe
# A15 ou B15 compte le nb de séance de rt interne



extraction_SAE = function(
  file = "Data/CANCERO_2025r.csv", 
  sep = ";",
  annee = 2022
  # select = c(CANCERO_A4,CANCERO_A2, CANCERO_A14,CANCERO_A15,CANCERO_A12,CANCERO_D19,CANCERO_E19,FI,FI_EJ),
  # rename = c(nb_sejour_cancer, Etab_RT, nb_traitement_rt,nb_seance_rt,nb_accelerateur,nb_rtpeute,nb_rtpeute_liberal),
  # filtre = 
  ){
  
  if(annee>2022){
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
  else{
    SAE = read.csv(file, sep = sep) |>
  select(
    AN,
    CANCERO_A4,
    CANCERO_A2,
    CANCERO_A14,
    CANCERO_A15,
    CANCERO_A12,
    FI,
    FI_EJ
  ) |>
  filter(CANCERO_A2 == 1 & CANCERO_A14 > 0) |>
  rename(
    annee = AN,
    nb_accelerateur = CANCERO_A12,
    nb_seance_rt = CANCERO_A15,
    nb_traitement_rt = CANCERO_A14,
    nb_sejour_cancer = CANCERO_A4,
    Etab_RT = CANCERO_A2
   )
  }
}

SAE_2025 = extraction_SAE(file = "Data/CANCERO_2025r.csv", annee = 2025)

SAE_2024 = extraction_SAE(file = "Data/CANCERO_2024.csv", annee = 2024)

SAE_2023 = extraction_SAE(file = "Data/CANCERO_2023r.csv", annee = 2023)

SAE_2022 = extraction_SAE(file = "Data/CANCERO_2022r.csv", annee = 2022)

SAE_2021 = extraction_SAE(file = "Data/CANCERO_2021r.csv", annee = 2021)

SAE_2020 = extraction_SAE(file = "Data/CANCERO_2020r.csv", annee = 2020)

SAE_2019 = extraction_SAE(file = "Data/CANCERO_2019r.csv", annee = 2019)

SAE_2018 = extraction_SAE(file = "Data/CANCERO_2018r.csv", annee = 2018)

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

## BDD de la pop total par dep, reg ou fr et mm chose pour les femmes ou les hommes seulement
Population_total <- read.csv2("Data_open/DS_ESTIMATION_POPULATION_data.csv") |> 
  filter((((TIME_PERIOD>2017 & TIME_PERIOD<2024 & OBS_STATUS_FR == "D") | (TIME_PERIOD %in% c(2024,2025)) & OBS_STATUS_FR == "PROV"))
    & AGE == '_T' &  UNIT_MEASURE == "PS" & REF_PERIOD == "_Z")

Pop_region_ancienne = Population_total |> filter(GEO_OBJECT=="DEP" & SEX == '_T') |> # filtre sur les departement et la pop totale du dep
  mutate(
    region_ancienne = ref_table_ancienne$ind[match(GEO, ref_table_ancienne$values)]
  ) |> 
    summarise(
    Pop_region_ancienne = sum(as.integer(OBS_VALUE) ),
    .by = c(TIME_PERIOD, region_ancienne)
  )

Pop_region_ancienne_femme = Population_total |> filter(GEO_OBJECT=="DEP" & SEX == 'F') |> # filtre sur les departements et la pop totale de femme du dep
  mutate(
    region_ancienne = ref_table_ancienne$ind[match(GEO, ref_table_ancienne$values)]
  ) |> 
    summarise(
    Pop_region_ancienne = sum(as.integer(OBS_VALUE) ),
    .by = c(TIME_PERIOD, region_ancienne)
  )

## Nb de RTpeute par femme dans les anciennes régions
RTpeute_par_femme = 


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
