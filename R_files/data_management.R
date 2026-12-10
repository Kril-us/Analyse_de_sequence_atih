# extraction PMSI partiel ----

# Hippocampe <- read.csv("Data/adju_incident_2018_2025_S1.csv", sep=";") %>%
#   filter_out(finess == "670020098" & annee_incidence<2022) %>%
#   mutate(
#     date_entree =  as.Date(date_entree, format = "%d/%m/%Y"),
#     date_sortie = as.Date(date_entree, format = "%d/%m/%Y"),
#     date_incidence = as.Date(date_incidence, format = "%Y-%m-%d")
#   ) %>%
#   # 1. Numéroter les actes pour chaque patient / identifiant
#   group_by(across(-acte)) %>%
#   mutate(num_acte = row_number()) %>%
#   ungroup() %ers le format large
#   pivot_w>%

#   # 2. Pivoter vider(
#     names_from = num_acte,
#     values_from = acte,
#     names_prefix = "acte_"
#   ) %>%
#   mutate(
#     NB_RT_Ksein = sum(
#       if_else(dp == "Z5101" & grepl('C50|C77|D05', dr), nbSeance, 0, missing = 0),
#       na.rm = TRUE
#     ),
#     .by = anonyme
#   )  %>%
#   # On associe à chaque Hôpital et chaque patiente à sa région
#     mutate(
  #   semestre_incidence = factor(
  #     paste0(year(date_incidence), "-S", semester(date_incidence)),
  #     levels = ordre_semestre
  #   )
  # ) %>%  mutate(
#     dep =  substr(finessGeoDP, 1, 2),
#     dep_patiente =  substr(codeGeo, 1, 2),
#     region_patiente = ref_table$ind[match(dep_patiente,ref_table$values)],
#     region = ref_table$ind[match(dep,ref_table$values)]
#   )

# Hippo <- Hippocampe %>%   filter(dp == "Z5101") %>%
#   select(c(anonyme, finessGeoDP, finess,annee_incidence, NB_RT_Ksein,
#            semestre_incidence, codeGeo, acte_1,ghm2,dp,dr, dep, dep_patiente, region, region_patiente)) %>%
#   summarise(
#     dep = first(dep),
#     dep_patiente = first(dep_patiente),
#     region = first(region),
#     region_patiente = first(region_patiente),
#     dp = first(dp),
#     dr = first(dr),
#     ghm2 = first(ghm2),
#     codeGeo = first(codeGeo),
#     finessGeoDP = first(finessGeoDP),
#     finess = first(finess),
#     annee_incidence = first(annee_incidence),
#     NB_RT_Ksein = first(NB_RT_Ksein),
#     semestre_incidence = first(semestre_incidence),
#     acte_1 = first(acte_1),
#     .by = anonyme)

# Extraction Hippo
Hippo <- read.csv("Data/Hippo.csv", sep = ";") %>%
  filter_out(finess == "670020098" & annee_incidence < 2022) %>%
  filter_out(ghm2 %in% c("28Z10Z", "17K081", "17K082", "17K091", "17K092")) |>
  mutate(
    date_incidence = as.Date(date_incidence, format = "%Y-%m-%d")
  ) |>
  # On associe à chaque Hôpital et chaque patiente à sa région
  mutate(
    semestre_incidence = factor(
      paste0(year(date_incidence), "-S", semester(date_incidence)),
      levels = ordre_semestre,
      ordered = T
    )
  ) %>%
  mutate(
    dep = substr(finessGeoDP, 1, 2),
    dep_patiente = substr(codeGeo, 1, 2),
    region_patiente = ref_table$ind[match(dep_patiente, ref_table$values)],
    region = ref_table$ind[match(dep, ref_table$values)],
    region_ancienne = ref_table_ancienne$ind[match(dep, ref_table_ancienne$values)]
  ) |>
  group_by(semestre_incidence, region_patiente) %>%
  mutate(reg_semestre_patiente = n()) %>%
  ungroup() %>%
  # Création des groupes de séances
  mutate(
    GROUPE_NB_RTsein = cut(
      NB_RT_Ksein,
      breaks = c(
        0,
        4,
        5,
        14,
        15,
        17,
        18,
        22,
        23,
        24,
        25,
        27,
        28,
        32,
        33,
        34,
        100
      ),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "trop court(0-4)",
        "ultra (5)",
        "(6-14)",
        "hypo modéré (15)",
        "(16-17)",
        "hypo + boost intégré (18)",
        "(19-22)",
        "hypo + boost séquentiel (23)",
        "(24)",
        "normo (25)",
        "(26-27)",
        "normo + boost intégré (28)",
        "(29-32)",
        "normo + boost séquentiel (33)",
        "(34)",
        "trop long (>34)"
      )
    )
  ) %>%
  # Création des groupes de séances
  mutate(
    GROUPE_NB_RTsein_court = cut(
      NB_RT_Ksein,
      breaks = c(0, 4, 5, 13, 24, 34, 100),
      include.lowest = TRUE, # Pour inclure le chiffre 1 dans le premier groupe
      labels = c(
        "exceptions (<5,6-13,>34)",
        "ultra (5)",
        "exceptions (<5,6-13,>34)",
        "hypo modéré (13-24)",
        "normo (25-34)",
        "exceptions (<5,6-13,>34)"
      )
    ),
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
  )  %>%
  #  Calculer la file active annuelle par FINESS et assigner la taille
  group_by(semestre_incidence, finessGeoDP) %>%
  mutate(vol_semestre_centre = n()) %>%
  ungroup() %>%
  mutate(
    taille_centre = case_when(
        vol_semestre_centre < 150 ~ "Petit centre (<150)",
      vol_semestre_centre >= 150 &
        vol_semestre_centre < 240 ~ "Centre moyen (150 - 240)",
      vol_semestre_centre >= 240 ~ "Gros centre (>= 240)"
    ),
    # Facteur ordonné pour que l'ordre logique apparaisse sur le graphique
    taille_centre = factor(
      taille_centre,
      levels = c(
        "Petit centre (<150)",
        "Centre moyen (150 - 240)",
        "Gros centre (>= 240)"
      )
    )
  ) %>%
  # c("ZZNL0470", "ZZNL0480", "ZZNL0450", "ZZNL0460")
  mutate(
    tech_RT = case_when(
      # 3D Conformationnelle classique
      ghm2 %in% c("28Z23Z", "28Z24Z") ~ "RT 3D",

      # IMRT / RCMI (regroupement des deux variantes de complexité)
      ghm2 == "28Z18Z" ~ "IMRT / RCMI",

      # Curiethérapie (séances ambulatoires et hospitalisations)
      # ghm2 %in%
      #   c("28Z10Z", "17K081", "17K082", "17K091", "17K092") ~ "Curiethérapie",

      # Techniques physiques spéciales (protons/hadronthérapie)
      ghm2 == "28Z11Z" ~ "Techniques spéciales",

      # Résiduels, hospitalisations générales et erreurs de groupage
      ghm2 %in%
        c(
          "17K041",
          "17K042",
          "17K043",
          "17K044",
          "28Z25Z",
          "90Z02Z",
          "17C082"
        ) ~ "Autre / Non spécifique",

      TRUE ~ "Non classé"
    ),

    tech_RT = factor(
      tech_RT,
      levels = c(
        "RT 3D",
        "IMRT / RCMI",
        "Curiethérapie",
        "Techniques spéciales",
        "Autre / Non spécifique",
        "Non classé"
      )
    ),
    type_cancer = case_when(
      ganglions == 1 ~ "ganglions",
      ganglions == 0 & insitu == 1 ~ "in situ",
      TRUE ~ "Autre"
    ),
    categ_pmsi = if_else(categ_pmsi == "Priv\xe9" | categ_pmsi == "PSPH/EBNL", "Privé", categ_pmsi),
    tps_period = hms(tps_trajet),
    tps_sec = period_to_seconds(tps_period),
    tps_min = tps_sec / 60
  )


# incidence par région et semestre issue de Hippocampe
incidence_reg_semestre <- Hippo %>%
  select(semestre_incidence, region_patiente) %>%
  summarise(
    incidente = sum(region_patiente != 0),
    .by = c(semestre_incidence, region_patiente)
  )


# On essaie d'approximer l'incidence par la chirurgie

proxy_incidence <- read.csv("Data/chir_proxy_incidence.csv", sep = ";") %>%
  distinct(anonyme, .keep_all = TRUE) %>% 
  # On associe à chaque Hôpital et chaque patiente à sa région
  mutate(
    # date_incidence = as.Date(date_incidence, format = "%d/%m/%Y") ,
    date_entree = as.Date(date_entree, format = "%d/%m/%Y"),
    date_sortie = as.Date(date_entree, format = "%d/%m/%Y") ,
    semestre_incidence = factor(
      paste0(year(date_incidence), "-S", semester(date_incidence)),
      levels = ordre_semestre
    ),
    dep = substr(finessGeoDP, 1, 2),
    # dep_patiente = substr(codeGeo, 1, 2),
    # region_patiente = ref_table$ind[match(dep_patiente, ref_table$values)],
    region = ref_table$ind[match(dep, ref_table$values)],
    region_ancienne = ref_table_ancienne$ind[match(dep, ref_table_ancienne$values)]
  )


chir_incidence_reg <- proxy_incidence %>%
  select(semestre_incidence, region_ancienne) %>%
  summarise(
    incidente = sum(region_ancienne != 0),
    .by = c(semestre_incidence, region_ancienne)
  )


# Extraction Hippo 2018 et 2025
Hippo_2018 <- read.csv("Data/adju_2018.csv", sep = ";") |>
  data_management()


Hippo_2025 <- read.csv("Data/adju_2025.csv", sep = ";") |>
  data_management()



#########################################
################ délai ##################
#########################################


# Étape A : Identifier, pour chaque patient, la PREMIÈRE radiothérapie
premiere_rt <- Hippo_2018 %>%
  filter(dp == "Z5101") %>%
  group_by(anonyme) %>%
  summarise(
    date_rt_1 = min(date_entree, na.rm = TRUE),
    .groups = "drop"
  )

# Étape B : Dernière chirurgie AVANT (ou le jour de) la première RT
derniere_chir <- Hippo_2018 %>%
  filter(chirurgie>0) %>%
  inner_join(premiere_rt, by = "anonyme") %>%
  filter(date_entree <= date_rt_1) %>%
  group_by(anonyme, date_rt_1) %>%
  summarise(
    date_chir_last = max(date_entree, na.rm = TRUE),
    .groups = "drop"
  )

# Étape C : Chimiothérapie (dp == "Z511") située ENTRE la dernière chirurgie et la 1re RT
# Remarque : selon votre question clinique, on prend ici la DERNIÈRE séance de chimio
# avant la 1re RT (fin de séquence chimio -> RT). Si vous voulez la PREMIÈRE chimio
# post-chirurgie, remplacez max() par min().
chimio_intermediaire <- Hippo_2018 %>%
  filter(dp == "Z511") %>%
  inner_join(derniere_chir, by = "anonyme") %>%
  filter(date_entree >= date_chir_last, date_entree <= date_rt_1) %>%
  group_by(anonyme) %>%
  summarise(
    a_chimio_entre_chir_rt = TRUE,
    date_chimio_ref = max(date_entree, na.rm = TRUE),
    nb_seances_chimio_inter = n(),
    .groups = "drop"
  )

# Étape D : Table finale au niveau patient avec les délais en jours
resultats_delais <- premiere_rt %>%
  left_join(derniere_chir %>% select(anonyme, date_chir_last), by = "anonyme") %>%
  left_join(chimio_intermediaire, by = "anonyme") %>%
  mutate(
    a_chimio_entre_chir_rt = coalesce(a_chimio_entre_chir_rt, FALSE),
    
    # 1. Délai dernière chirurgie -> première radiothérapie (en jours)
    delai_chir_rt_jours = as.numeric(difftime(date_rt_1, date_chir_last, units = "days")),
    
    # 2. Délai chimiothérapie (Z511) -> première radiothérapie UNIQUEMENT s'il y a chimio entre les deux
    delai_chimio_rt_jours = if_else(
      a_chimio_entre_chir_rt,
      as.numeric(difftime(date_rt_1, date_chimio_ref, units = "days")),
      NA_real_
    )
  )
