# cancero_A2 -> traitement rt
# CANCERO_A4 -> nb de séjour en mco pour cancer
# A14 - A15 - B15
# FI -> finess geo ?
# A14 -> compte le nb de traitment de RT externe
# A15 ou B15 compte le nb de séance de rt interne





SAE_2025 = extraction_SAE(file = "Data_open/CANCERO_2025r.csv", annee = 2025)

SAE_2024 = extraction_SAE(file = "Data_open/CANCERO_2024.csv", annee = 2024)

SAE_2023 = extraction_SAE(file = "Data_open/CANCERO_2023r.csv", annee = 2023)

SAE_2022 = extraction_SAE(file = "Data_open/CANCERO_2022r.csv", annee = 2022)

SAE_2021 = extraction_SAE(file = "Data_open/CANCERO_2021r.csv", annee = 2021)

SAE_2020 = extraction_SAE(file = "Data_open/CANCERO_2020r.csv", annee = 2020)

SAE_2019 = extraction_SAE(file = "Data_open/CANCERO_2019r.csv", annee = 2019)

SAE_2018 = extraction_SAE(file = "Data_open/CANCERO_2018r.csv", annee = 2018)

SAE_18_25 = bind_rows(SAE_2018,SAE_2019,SAE_2020,SAE_2021,SAE_2022,SAE_2023,SAE_2024,SAE_2025)

rm(SAE_2018,SAE_2019,SAE_2020,SAE_2021,SAE_2022,SAE_2023,SAE_2024,SAE_2025)

# write.csv(SAE_18_25, "Data_open/SAE_18_25.csv")



Finess <- read.csv2(
  "Data/finess.csv",
  header = FALSE, # Indique qu'il n'y a pas le nom des colonnes
  skip = 1, # Ignore la 1ère ligne de métadonnées
  stringsAsFactors = FALSE
) |>
  #slice(1:102940) |>
  select(V2, V14, V20, V21, V19) |>
  rename(
    finessgeo = V2,
    dep = V14,
    type_etab_long = V20,
    categ_geo = V21,
    categ_detail_geo = V19
  ) |> filter(!is.na(categ_geo)) # remove duplicates without informations

# merge de la base SAE et des données établissement pour différencier public/privé
SAE_finess <- SAE_18_25 |>
  merge(Finess, by.x = "FI", by.y = "finessgeo" ) |>
  mutate(
    categ_pmsi = case_when(
      categ_geo == 1104 ~ "CLCC",
      categ_detail_geo %in% c("292", "355") ~ "CH",
      categ_detail_geo == "101" ~ "CHR/U",
      categ_detail_geo %in% c("129", "365", "695", "696", "697", "698", "699") ~ "Privé"
      #      categ_detail_geo %in% c("129","365") ~ "privé",
    ),
    public_prive = if_else(categ_detail_geo %in% c("129", "365", "695", "696", "697", "698", "699"),"privé","public")
  ) |>
  mutate( # attribution des ancienne région avec le département
    region_ancienne = ref_table_ancienne$ind[match(dep, ref_table_ancienne$values)],
    region_ancienne = if_else(dep %in% c("9A", "9B", "9D"),"DROM_COM",region_ancienne)
  )

## Population INSEE ----
## BDD de la pop total par dep, reg ou fr et mm chose pour les femmes ou les hommes seulement
Population_total <- read.csv2("Data_open/DS_ESTIMATION_POPULATION_data.csv") |> 
  filter((((TIME_PERIOD>2017 & TIME_PERIOD<2024 & OBS_STATUS_FR == "D") | (TIME_PERIOD %in% c(2024,2025)) & OBS_STATUS_FR == "PROV"))
    & AGE == '_T' &  UNIT_MEASURE == "PS" & REF_PERIOD == "_Z")

# Population totale dans les région anciennes par an
Pop_region_ancienne = Population_total |> filter(GEO_OBJECT=="DEP" & SEX == '_T') |> # filtre sur les departement et la pop totale du dep
  mutate(
    region_ancienne = ref_table_ancienne$ind[match(GEO, ref_table_ancienne$values)]
  ) |> 
    summarise(
    Pop_region_ancienne = sum(as.integer(OBS_VALUE) ),
    .by = c(TIME_PERIOD, region_ancienne)
  )

# Population Femme dans les région anciennes par an
Pop_region_ancienne_femme = Population_total |> filter(GEO_OBJECT=="DEP" & SEX == 'F') |> # filtre sur les departements et la pop totale de femme du dep
  mutate(
    region_ancienne = ref_table_ancienne$ind[match(GEO, ref_table_ancienne$values)]
  ) |> 
    summarise(
    Pop_region_ancienne = sum(as.integer(OBS_VALUE) ),
    .by = c(TIME_PERIOD, region_ancienne)
  )



SAE_region_anc <- SAE_finess |>
  summarise(
    nb_rt_public = sum(nb_seance_rt[public_prive == "public"]),
    nb_seance_rt = sum(nb_seance_rt),
    nb_traitement_public = sum(nb_traitement_rt[public_prive == "public"]),
    nb_traitement_rt = sum(nb_traitement_rt),
    nb_rtpeute_public = sum(nb_rtpeute),
    nb_rtpeute = sum(nb_rtpeute_liberal + nb_rtpeute),
    .by = c(region_ancienne,annee)
  )

## Nb de RTpeute par femme dans les anciennes régions
RTpeute_par_femme = SAE_region_anc |> 
  merge(Pop_region_ancienne_femme, by.x = c("region_ancienne","annee"), by.y =  c("region_ancienne","TIME_PERIOD"))




## Map radiothérapeute pour 100 000 femmes
# Jointure et calcul du taux pour 100 000 femmes
donnees_carte <- RTpeute_par_femme |>
  filter(annee == 2025) |>  
  mutate(
    # Calcul de la densité pour 100 000 femmes
    densite_rt = (nb_rtpeute_public / Pop_region_ancienne) * 100000
  )

