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





## Map radiothérapeute pour 100 000 femmes

# Chargement des packages nécessaires
library(dplyr)
library(sf)
library(leaflet)
library(htmltools)

# Récupération des données spatiales (anciennes régions)
url_geojson <- "https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/regions-avant-redecoupage-2015.geojson"
regions_sf <- st_read(url_geojson, quiet = TRUE) |> 
  mutate(
    nom = case_when(
      code == "25" ~ "Basse_Normandie",
      code == "21" ~ "Champagne_Ardenne",
      code == "43" ~ "Franche_Comte",
      code == "23" ~ "Haute_Normandie",
      code =="91" ~ "Languedoc_Roussillon",
      code =="73" ~ "Midi_Pyrenees",
      code == "31" ~ "Nord_Pas_de_Calais",
      code == "52" ~ "Pays_de_la_Loire",
      code == "54" ~ "Poitou_Charentes",
      code == "93" ~ "PACA",
      code == "82" ~ "Rhone_Alpes",
      code == "11" ~ "Ile_de_France",
      code =="42" ~ "Alsace",
      code == "72" ~ "Aquitaine",
      code == "83" ~ "Auvergne",
      code == "26" ~ "Bourgogne",
      code == "53" ~ "Bretagne",
      code == "24" ~ "Centre",
      code == "94" ~ "Corse",
      code == "74" ~ "Limousin",
      code == "41" ~ "Lorraine",
      code == "22" ~ "Picardie"
    )
  )


        
# Jointure et calcul du taux pour 100 000 femmes
donnees_carte <- RTpeute_par_femme |>
  filter(annee == 2025) |>  
  mutate(
    # Calcul de la densité pour 100 000 femmes
    densite_rt = (nb_rtpeute_public / Pop_region_ancienne) * 100000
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
