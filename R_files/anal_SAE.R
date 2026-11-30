# cancero_A2 -> traitement rt
# CANCERO_A4 -> nb de séjour en mco pour cancer
# A14 - A15 - B15
# FI -> finess geo ?
# A14 -> compte le nb de traitment de RT externe
# A15 ou B15 compte le nb de séance de rt interne

SAE <- read.csv("Data/CANCERO_2024r.csv", sep = ";") |>
  select(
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


Finess <- read.csv2(
  "Data/finess.csv",
  header = FALSE, # Indique qu'il n'y a pas le nom des colonnes
  skip = 1, # Ignore la 1ère ligne de métadonnées
  stringsAsFactors = FALSE,
  sep = ","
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


SAE_finess <- SAE |>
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
  summary(
    part_rt_public = sum(nb_seance_rt[public_prive == "public"]) /
      sum(nb_seance_rt),
    part_traitement_public = sum(nb_traitement_rt[public_prive == "public"]) /
      sum(nb_traitement_rt),
    part_rtpeute_public = ,
    .by = region_ancienne
  )
