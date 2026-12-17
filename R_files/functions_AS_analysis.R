



## Autres fonction utiles ----

# short.plot = function(data, geom = "area",  by = c(semestre_incidence,region),  patiente_ou_rt = "patiente",  title = "Evolution de la RT",  subtitle = "2018-2025",  legend.position = "auto",  complete = F,  fill = GROUPE_NB_RTsein_court,  color_manual = F,  facet_wrap = F,)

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

seq_save <- function(
  couleurs = c("#f0a855", "#f0e555", "#4DAF4A", "#984EA3", "#377EB8","#E41A1C","#1101019c"),
  file_name = "rapport_evo_schema/graph/seq/seqplot.png",
  scenario = session_trans_2018,
  granularite = "séance",
  intervalle = "2025-S1",
  type = "i",
  position_legend = "auto",
  width = 20,
  height = 10,
  taille_legend = 1.5
){

cpal(scenario$seq_obj) <- couleurs
png(filename = file_name,
  width = width,height = height, units = "in", res = 300)
seqplot(
  type = type,
  scenario$seq_obj,
  group = scenario$clusters$cluster,
  sortv = scenario$mds,
  main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  xlab = paste0("Position dans la séquence (",granularite,")"),
  ylab = "Séquences individuelles",
  with.legend = position_legend,
  cex.legend = taille_legend
)
dev.off()
}

# Fonction pour générer n dates consécutives sans weekend
add_business_days <- function(start_date, n) {
  if (n <= 0) return(as.Date(character(0)))
  # On prend une marge suffisante pour absorber les weekends
  dates_seq <- seq(from = start_date, by = "day", length.out = max(n * 3, 7))
  weekdays_only <- dates_seq[!weekdays(dates_seq) %in% c("Saturday", "Sunday", "samedi", "dimanche")]
  return(weekdays_only[seq_len(n)])
}


# data management pour les clusters
data_management <- function(data){
  data |> 
  filter_out(finess == "670020098" & annee_incidence<2022) |> 
  filter(any(nbSeance < 2 & dp =="Z5101"), .by = anonyme) |>
  mutate(
    NB_RT_Ksein = sum(
      if_else(dp == "Z5101" & grepl('C50|C77|D05', dr), pmax(nbSeance,1), 0),
      na.rm = TRUE
    ),
    .by = anonyme
  ) |> 
  mutate(
    mois_incidence = factor(paste0(year(date_incidence), "-", month(date_incidence)), ordered = TRUE),
    semestre_incidence = factor(paste0(year(date_incidence), "-S", semester(date_incidence)), ordered = TRUE),
    date_entree =  as.Date(date_entree, format = "%d/%m/%Y"),
    date_sortie = as.Date(date_entree, format = "%d/%m/%Y"),
    date_incidence = as.Date(date_incidence, format = "%Y-%m-%d")
  ) %>%  mutate(
    dep =  substr(finessGeoDP, 1, 2),
    dep_patiente =  substr(codeGeo, 1, 2),
    region_patiente = ref_table$ind[match(dep_patiente,ref_table$values)],
    region = ref_table$ind[match(dep,ref_table$values)]
  ) |> mutate(chirurgie = replace_na(chirurgie, 0))|> 
  group_by(anonyme) |> 
    # Déplier les lignes Z5101 selon leur volume de séances déclaré
  # uncount(weights = if_else(dp == "Z5101", nbSeance, 1L), .remove = FALSE) |>
  arrange(date_entree, .by_group = TRUE) |> 
  group_modify(~ {
    d <- .x
    rt_idx <- which(d$dp == "Z5101")
    
    # Repérage : au moins 2 RT avec la même date chez cette patiente
    has_duplicates <- length(rt_idx) > 1 && any(table(d$date_entree[rt_idx]) > 1)

    # Repérage : au moins 2 Séance sur la même ligne de RT
    # has_nbSeance <- any(d$dp == "Z5101" & d$nbSeance >1)

    # Si la patiente a au moins une ligne groupée avec nbSeance > 1
    # if (has_nbSeance) {
      
      # Récupération du volume total de RT et de la première date connue
      # n_rt <- first(d$NB_RT_Ksein)
      # first_rt_date <- min(d$date_entree, na.rm = TRUE)
      
      # Décalage si la première séance tombe un weekend
      # if (weekdays(first_rt_date) %in% c("Saturday", "samedi")) {
      #   first_rt_date <- first_rt_date + 2
      # } else if (weekdays(first_rt_date) %in% c("Sunday", "dimanche")) {
      #   first_rt_date <- first_rt_date + 1
      # }
      
      # # Génération du calendrier ouvré pour les n séances
      # rt_dates <- add_business_days(first_rt_date, n_rt)
      
      # # Modèle de ligne RT basé sur la première ligne de RT
      # template_rt <- rt_idx |> slice(1)
      
      # # Création des n lignes de RT aplaties
      # new_rt_rows <- template_rt |> 
      #   slice(rep(1, n_rt)) |> 
      #   mutate(
      #     date_entree = rt_dates,
      #     nbSeance = 1L
      #   )
      
      # # On retire toutes les anciennes lignes de RT et on insère les nouvelles
      # d <- bind_rows(
      #   d |> filter(dp != "Z5101"),
      #   new_rt_rows
      # )
# } 
  if (has_duplicates ) {
      n_rt <- length(rt_idx)
      first_rt_date <- max(d$date_entree[rt_idx], na.rm = TRUE)
      
      # Si la première date tombe un weekend, report au lundi
      if (weekdays(first_rt_date) %in% c("Saturday", "samedi")) {
        first_rt_date <- first_rt_date + 2
      } else if (weekdays(first_rt_date) %in% c("Sunday", "dimanche")) {
        first_rt_date <- first_rt_date + 1
      }
      
      # Attribution séquentielle des jours ouvrés uniquement sur les lignes RT
      d$date_entree[rt_idx] <- add_business_days(first_rt_date, n_rt)
    }
    
    return(d)
  }) |> 
  arrange(anonyme, date_entree) |> 
  ungroup() |> 
    mutate(
      dp_mot = case_when(
        dp == "Z5101" ~ "Radiothérapie",
        dp == "Z5100" ~ "Séance de préparation à la RT",
        dp == "Z511"  ~ "Chimiothérapie" ,
        chirurgie > 0 ~ "Chirurgie",
        TRUE ~ "Autre" 
      ),
      dp_mot_long = case_when(
        dp == "Z5101" ~ "Radiothérapie",
        dp == "Z5100" ~ "Séance de préparation à la RT",
        dp == "Z511" & flag_immuno ==1 ~ "Immunothérapie" ,
        dp == "Z511" & ( flag_Pertu==1) ~ "Autre" ,
        dp == "Z511" &  flag_Trastu ==1 ~ "Trastuzumab",
        dp == "Z511"  ~ "Chimiothérapie" ,
        chirurgie > 0 ~ "Chirurgie",
        TRUE ~ "Autre" 
      )
    ) 
}
  
  





### Compte le nombre d'actes cibles présents dans une séance ----

compter_actes_seance <- function(df, liste_actes, col_name = "nb_actes_cibles") {
  
  df <- df %>% filter(!grepl("^C79|C78|C80",dr) | !grepl("^C79|C78|C80",dp))
  # 1. Sélectionne automatiquement toutes les colonnes qui commencent par "Acte_"
  matrice_actes <- df %>% dplyr::select(dplyr::starts_with("Acte_"))
  
  # 2. Vérifie pour chaque cellule si l'acte est dans la liste cible
  matrice_presence <- as.matrix(matrice_actes) %in% liste_actes
  
  # 3. Remet la matrice aux bonnes dimensions et somme par ligne
  dim(matrice_presence) <- dim(matrice_actes) 
  df[[col_name]] <- rowSums(matrice_presence, na.rm = TRUE)
  
  return(df)
}



## PREP Hippocampe ----


prep_hippocampe <- function(
                      data = Hippocampe,
                      t0_type = c("prep", "1st_rt", "chirurgie","incidence","auto"), # auto donne la comme début le premier traitment entre RT, chimio et chir
                      keep_breast_cancer_only = TRUE,
                      filter_dp = c("Z5100", "Z5101","Z511"),
                      filter_out = NULL,
                      chimio_adju_RT = F,
                      label_clean = dp_mot_long
) {
  
  t0_type <- match.arg(t0_type)

  res <- data |> 
  mutate(
    date_entree = as.Date(date_entree),
    label_clean = {{ label_clean }}
  )
  
  
  # 1. Filtrage sur Cancer du Sein (C50) si demandé
  if (keep_breast_cancer_only) {
    res <- res |> 
      filter(grepl('^C50', dr) | grepl("^C50", dp))
  }
  
  # 2. Filtrage des DP d'intérêt
  
  if (!is.null(filter_dp)) {
    res <- res |> 
      mutate(
        dp = if_else(dp %in% filter_dp | chirurgie > 0, dp, "Autre"),
        dp = if_else(chirurgie > 0, "chirurgie", dp)
      )
  }

  if (chimio_adju_RT){
    res <- res |>
      # 1. Calculer la date de la 1ère radiothérapie par patiente
  mutate(
    date_1ere_radio = if (any(dp == "Z5101", na.rm = TRUE)) {
      min(date_entree[dp == "Z5101"], na.rm = TRUE)
    } else {
      as.Date(NA)
    },
    .by = anonyme
  ) %>%
  # 2. Exclure les chimios (Z511) faites après cette date
  filter(
    !(dp %in% "Z511" & !is.na(date_1ere_radio) & coalesce(date_entree > date_1ere_radio, FALSE))
  ) %>%
  # 3. (Optionnel) Retirer la colonne temporaire
  select(-date_1ere_radio)
  }

  if(!is.null(filter_out)){
    res <- res |> 
      filter_out(label_clean %in% filter_out)
  }
  
  
  # 3. Identification dynamique de t0 par patiente
  res <- res |> 
    group_by(anonyme) |> 
    mutate(
      NB_RT_Ksein = first(NB_RT_Ksein),
      t0_date = if (first(t0_type) == "auto"){
        min(date_entree[dp == "Z5100" | dp ==  "Z5101" | dp ==  "Z511" | chirurgie > 0], na.rm = TRUE)
      } else if (first(t0_type) == "prep") {
        min(date_entree[dp == "Z5100"], na.rm = TRUE)
      } else if (first(t0_type) == "1st_rt") {
        min(date_entree[dp == "Z5101"], na.rm = TRUE)
      } else if (first(t0_type) == "chirurgie") {
        min(date_entree[chirurgie > 0], na.rm = TRUE)
      } else if (first(t0_type) == "incidence") {
        date_incidence
      } else {
        as.Date(NA)
      },
      t0_date = if_else(is.infinite(t0_date), as.Date(NA), t0_date)
    ) |>
    # Exclure les patientes sans t0 valide
    filter(!is.na(t0_date)) |> 
    # Calcul de l'écart relatif en jours par rapport à t0
    mutate(day_rel = as.numeric(difftime(date_entree, t0_date, units = "days"))) |> 
    # On garde les événements à partir de t0 (ou légèrement avant si besoin)
    filter(day_rel >= 0) |> 
    ungroup()
  return(res)
}


## Transformation en sequence ----


make_sequence_matrix <- function(prep_data,
                                 granularity = c("day", "week", "session"),
                                 max_time = 60,
                                 state_absence = FALSE) {
  
  granularity <- match.arg(granularity)
  
  max_time <- prep_data |>
    filter(day_rel < max_time) |> # valeur supposée du max de la longueur du traitement en jour entre la séance de préparation et la dernière RT du sein
    pull(day_rel) |> 
    max(na.rm = T)
  
  # 1. Extraction des métadonnées par patiente (anonyme + NB_RT_Ksein)
  meta_patient <- prep_data |> group_by(anonyme) |> 
    summarise(NB_RT_Ksein = first(NB_RT_Ksein),
  .groups = "drop")
  
  # 1. Combinaison des événements le même jour (Co-occurrences)   ###  daily_data <- prep_data |> summarise(State = if ("Z5101" %in% dp){"Z5101"} else {paste(sort(unique(dp)), collapse = "-")},.by = c(anonyme, day_rel))
  # Définition d'un ordre de priorité décroissant
priority_order <- c( "Radiothérapie", "Chirurgie", "Immunothérapie","Chimiothérapie","Séance de préparation à la RT", "Autre", "repos")


daily_data <- prep_data |> 
  summarise(
    State = {
      # Récupère l'élément présent qui apparaît le plus tôt dans la liste de priorité
      match_idx <- match(priority_order, label_clean)
      best <- priority_order[!is.na(match_idx)][1]
      
      # Si aucun état prioritaire n'est trouvé, repli sur le premier ou concaténation
      if (!is.na(best)) best else paste(sort(unique(label_clean)), collapse = "-")
    },
    .by = c(anonyme, day_rel)
  )
  
  
  # 2. Structuration selon la granularité choisie
  if (granularity == "day") {
    
    # Grille complète Patient x Jour (de 0 à max_time)
    seq_wide <- daily_data |> 
      filter(day_rel <= max_time) 
    
    if(state_absence != FALSE){
      seq_wide <- seq_wide |> 
        complete(anonyme, day_rel = 0:max_time, fill = list(State = state_absence))
    }
    
    seq_wide <- seq_wide|> 
      pivot_wider(
        names_from = day_rel, 
        values_from = State,
        names_sort = TRUE
      )
    
    
  } else if (granularity == "week") {
  
  max_weeks <- max_time %/% 7
  
  # Ordre de priorité des états au cours d'une même semaine
  week_priority <- c("chirurgie", "Z5101", "Z511","Z5100","Autre")
  
  seq_wide <- daily_data |> 
    mutate(week_num = (day_rel %/% 7) + 1) |> 
    filter(week_num <= max_weeks) |> 
    group_by(anonyme, week_num) |> 
    summarise(
      State = {
        m <- match(week_priority, State)
        best <- week_priority[!is.na(m)][1]
        if (!is.na(best)) best else State[1]
      },
      .groups = "drop"
    )
  
  # Remplacement des semaines vides par l'état d'absence choisi (ex: "repos")
  if (state_absence != FALSE) {
    seq_wide <- seq_wide |> 
      complete(anonyme, week_num = 1:max_weeks, fill = list(State = state_absence))
  }
  
  seq_wide <- seq_wide |> 
    pivot_wider(names_from = week_num, values_from = State, names_sort = TRUE)
  

    
  } else if (granularity == "session") {
    # Séquence basée uniquement sur le rang de passage (sans notion de temps)
    seq_wide <- daily_data |> 
      arrange(anonyme, day_rel) |> 
      mutate(num_seance = row_number(), .by = anonyme) |> 
      filter(num_seance <= max_time) |> 
      pivot_wider(
        id_cols = anonyme,
        names_from = num_seance, 
        values_from = State,
        names_glue = "{.value}{num_seance}", # Fusionne le nom de base et le numéro (ex: SEANCE1)
        names_sort = TRUE
      )
    
    if(state_absence != FALSE){
      seq_wide <- seq_wide |>
        mutate_all( ~replace(., is.na(.), state_absence))
    }
  }  
  
  
  # Aligner meta_patient sur l'ordre exact des lignes de seq_wide
  meta_patient <- tibble(anonyme = seq_wide$anonyme) |> 
    left_join(meta_patient, by = "anonyme")
  
  
  # 3. Création de l'objet TraMineR (stslist)
  matrix_data <- seq_wide |> select(-anonyme)
  seq_obj <- TraMineR::seqdef(matrix_data)
  
  return(list(seq_obj = seq_obj, meta = meta_patient))
}



## ANALYSE DE SEQUENCE ----


run_sequence_analysis <- function(seq_data,
                                  prep_data = prep,
                                  cost_method = "CONSTANT",
                                  cval = 2,
                                  indel = "auto",
                                  seq_distance = "OM",
                                  nb_cluster = 4,
                                  hclust_method = "ward.D2",
                                  plot = TRUE,
                                  missing = FALSE,
                                  step = 1,
                                  otto = 1) {
  
  seq_obj <- seq_data$seq_obj
  
  # 1. Matrice de coût de substitution
  costs <- seqsubm(seq_obj, method = cost_method, cval = cval, with.missing = missing)
  
  # 2. Distance Optimal Matching (OM) & Modélisation
  
  dist_matrix <- seqdist(
    seq_obj, method = seq_distance, indel = indel, sm = costs, with.missing = missing, step = step, otto = otto)
  hc <- hclust(as.dist(dist_matrix), method = hclust_method)
  clusters <- cutree(hc, k = nb_cluster)
  
  # 3. Association des résultats avec les métadonnées
  res_df <- seq_data$meta |> 
    mutate(cluster = factor(clusters, labels = paste("Cluster", 1:nb_cluster)))
  
  # 4. Graphiques
  plots <- list()
  if (plot) {
    # Positionnement MDS pour trier le plot de séquences
    mds <- cmdscale(dist_matrix, k = 1)
    
    # Plot I : Séquences individuelles groupées par cluster
    plots$seq <- ggseqiplot(
      seq_obj, 
      group = res_df$cluster,
      sortv = mds,
      ) + 
      # scale_color_manual(values = couleurs_etats) +
      labs(
        title = paste0(nb_cluster," cluster"),
        main = paste0("Séquences (", seq_distance,", Costs: ", cost_method, ", Indel: ", indel, ")")
    )
    
    # Plot II : Index de Silhouette pour choisir k
    #plots$sil <- fviz_nbclust(as.matrix(dist_matrix), hcut, method = "silhouette", k.max = 12) +
    #  labs(
    #    title = "Optimisation du nombre de clusters (Silhouette)", 
    #    subtitle = paste0("Séquences (", seq_distance,", Costs: ", cost_method, ", Indel: ", indel, ")")
    #  )
    
    # Plot II.5 : Dendogram
    plots$dendo <-  agnes(as.dist(dist_matrix), method="ward", keep.diss=FALSE)
    
    # Plot III : Distribution du nombre de séances de RT par cluster 
    
    plots$rt_count <- res_df |> filter(NB_RT_Ksein < 40) |> ggplot( aes(x = NB_RT_Ksein, group = cluster, fill = cluster)) + 
      geom_histogram(binwidth = 1) +
      labs(
        title = paste0("Patientes avec le même nombre de séances de RT et ", nb_cluster, " clusters"),
        subtitle = paste0("distance", seq_distance,"). Seulement avec moins de 40 RT"),
        x = "Nombre total de séances de RT (sein)",
        y = "Nombre de patientes",
        fill = "Typologie"
      ) +
      theme_minimal()
  }
  
  
  
  # Restitution sous forme d'une liste structurée
  return(list(
    clusters = res_df,
    seq_obj = seq_obj,
    dist_matrix = dist_matrix,
    hclust = hc,
    plots = plots,
    costs = costs,
    mds = mds
  ))
}

