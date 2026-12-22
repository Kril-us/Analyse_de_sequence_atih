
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
SAE_part_publique_fr = ggplot(part_public_fr_long, aes(x = annee, y = valeur, color = indicateur)) +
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

saveRDS(map_data, file = "rapport_evo_schema/tableau/map_data_rt_2025.rds")
