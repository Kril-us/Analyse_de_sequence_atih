# ==============================================================================
# SCRIPT EXTRACTION PMSI MCO - ATIH (Teradata via R / dbplyr)
# COHORTE CANCER DU SEIN INCIDENT & RT ADJUVANTE
# ==============================================================================


# ==============================================================================
# 0. PARAMÈTRES MODULABLES & CONNEXION
# ==============================================================================

# --- Connexion Teradata ---
con <- pRatihque::connection_database()





# ==============================================================================
# 1. INCIDENCE CANCER DU SEIN (2016 - 2025 S1) & COHORTE 2018+
# ==============================================================================

incidence_filtre <- map(annees_toutes, function(an) {
  q <- tbl_atih(schema_mco(an), "fixe") |>
    filter(
      ano_retour == "000000000",
      sql("dr LIKE 'C50%' OR dr LIKE 'D05%' OR dp LIKE 'C50%' OR dp LIKE 'D05%'")
    )
  
  if (!is.null(annee_partielle) && an == annee_partielle) {
    q <- q |> filter(sql(paste0("CAST(mois AS INTEGER) <= ", mois_max_partiel)))
  }
  
  q |>
    ajouter_dates_si_ancien(an) |>
    select(anonyme, ident, dp, dr, ano_retour, duree, date_entree, date_sortie, annee, mois)
}) |>
  reduce(union_all)

# Matérialisation sur Teradata (Volatile Table) pour accélérer les jointures suivantes
incidence_2018_2024 <- incidence_filtre |>
  group_by(anonyme) |>
  summarise(
    date_incidence  = min(date_entree, na.rm = TRUE),
    annee_incidence = min(annee, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(annee_incidence > !!as.character(max(annees_washout))) |>
  compute(name = "incidence_2018_2024", temporary = TRUE, overwrite = TRUE)

# ==============================================================================
# 2. EXTRACTION DES SÉJOURS MCO (mco_fixe & mco_fixe_long)
# ==============================================================================

mco_fixe <- map(annees_etude, function(an) {
  tbl_atih(schema_mco(an), "fixe") |>
    filter(ano_retour == "000000000") |>
    ajouter_dates_si_ancien(an) |>
    inner_join(incidence_2018_2024, by = "anonyme") |>
    select(
      anonyme, ident, finess, codegeo, dp, dr, nbtotdiag, ghm2, ghs, rumdudp,
      ano_retour, date_entree, date_sortie, age, nbacte, nbseance, sexe,
      annee_incidence, date_incidence, annee
    )
}) |>
  reduce(union_all) |>
  compute(name = "mco_fixe", temporary = TRUE, overwrite = TRUE)

# Restriction aux séjours dans les 18 mois suivant l'incidence
mco_fixe_long <- mco_fixe |>
  filter(
    date_entree >= date_incidence,
    sql("date_entree <= ADD_MONTHS(date_incidence, 18)")
  ) |>
  compute(name = "mco_fixe_long", temporary = TRUE, overwrite = TRUE)

liste_ident <- mco_fixe_long |>
  distinct(ident, anonyme,annee) |>
  compute(name = "liste_ident", temporary = TRUE, overwrite = TRUE)

# ==============================================================================
# 3. acteS CCAM & DAS (mco_acte_long & mco_das_long)
# ==============================================================================

mco_acte_long <- map(annees_etude, function(an) {
  tbl_atih(schema_mco(an), "acte") |>
    filter(acte %in% !!actes_chir_all) |>
    inner_join(
      liste_ident |> filter(annee == !!as.character(an)),
      by = "ident"
    ) |>
    select(ident, acte, rum, acte_nbfois, anonyme)
}) |>
  reduce(union_all) |>
  compute(name = "mco_acte_long", temporary = TRUE, overwrite = TRUE)

# Note : contrairement au SAS d'origine qui pointait sur mco18bd.diag pour toutes
# les années, la boucle interroge bien le bon millésime mcoXXbd.diag chaque année.
mco_das_long <- map(annees_etude, function(an) {
  diag_an <- tbl_atih(schema_mco(an), "diag") |>
    filter(sql("diag LIKE 'C%'")) |>
    select(ident, diag)
  
  mco_fixe |>
    filter(annee == !!as.character(an)) |>
    left_join(diag_an, by = "ident")
}) |>
  reduce(union_all) |>
  compute(name = "mco_das_long", temporary = TRUE, overwrite = TRUE)

# ==============================================================================
# 4. COHORTE RT ADJUVANTE + CHIRURGIE SANS MÉTASTASES
# ==============================================================================

rt_Ksein_ano_w_meta <- mco_fixe_long |>
  filter(
    dp == "Z5101" & !(ghm2 %in% c("28Z10Z", "17K081", "17K082", "17K091", "17K092")),
    sql("dr LIKE 'C773%' OR dr LIKE 'C50%' OR dr LIKE 'D05%'")
  ) |>
  distinct(anonyme)

rt_Ksein_ano_meta <- mco_das_long |>
  filter(
    dp %in% c("Z5101", "Z511"),
    sql("NOT (dr LIKE 'C773%' OR dr LIKE 'C50%' OR dr LIKE 'D05%')"),
    sql("NOT (diag LIKE 'C773%' OR diag LIKE 'C50%' OR diag LIKE 'D05%')")
  ) |>
  distinct(anonyme)

chir_ano <- mco_acte_long |>
  filter(acte %in% !!actes_chir_exerese) |>
  distinct(anonyme) |>
  compute(name = "chir_ano", temporary = TRUE, overwrite = TRUE)

rtchir_k_sein_ano <- rt_Ksein_ano_w_meta |>
  anti_join(rt_Ksein_ano_meta, by = "anonyme") |>
  inner_join(chir_ano, by = "anonyme") |>
  compute(name = "rtchir_k_sein_ano", temporary = TRUE, overwrite = TRUE)

mco_fixe_rt_neo <- mco_fixe_long |>
  inner_join(rtchir_k_sein_ano, by = "anonyme")

# Nombre de chirurgies d'exérèse par séjour chirurgical
nb_chir <- mco_acte_long |>
  group_by(anonyme, ident) |>
  summarise(nb_chirurgies = n(), .groups = "drop")

fixe_chir <- mco_fixe_rt_neo |>
  left_join(nb_chir, by = c("anonyme", "ident")) |>
  mutate(
    chirurgie = if_else(sql("ghm2 LIKE '__C%'"), coalesce(nb_chirurgies, 0L), NA_integer_)
  ) |>
  select(-nb_chirurgies) |>
  compute(name = "fixe_chir", temporary = TRUE, overwrite = TRUE)

# Chimio néo-adjuvante (dans les 9 mois avant la 1ère chirurgie)
v_1ere_chirurgie <- fixe_chir |>
  filter(chirurgie > 0) |>
  group_by(anonyme) |>
  summarise(premiere_chirurgie = min(date_entree, na.rm = TRUE), .groups = "drop")

v_1ere_chimio <- fixe_chir |>
  filter(sql("dp LIKE 'Z511%'")) |>
  group_by(anonyme) |>
  summarise(premiere_chimio = min(date_entree, na.rm = TRUE), .groups = "drop")

ano_chimio_neo_adju <- fixe_chir |>
  left_join(v_1ere_chirurgie, by = "anonyme") |>
  left_join(v_1ere_chimio, by = "anonyme") |>
  mutate(
    top_chimio_neo_adjuvante = if_else(
      !is.na(premiere_chimio) & !is.na(premiere_chirurgie) &
        premiere_chimio < premiere_chirurgie &
        sql("premiere_chimio >= ADD_MONTHS(premiere_chirurgie, -9)"),
      1L, 0L
    )
  ) |>
  select(-premiere_chirurgie, -premiere_chimio) |>
  compute(name = "ano_chimio_neo_adju", temporary = TRUE, overwrite = TRUE)

# ==============================================================================
# 5. ENRICHISSEMENT (FINESS GÉO, DISTANCES, INDICATRICES, LISTE EN SUS)
# ==============================================================================

# --- FINESS géographique ---
rt_adju_finessGeo <- map(annees_etude, function(an) {
  geo_an <- tbl_atih(schema_mco(an), "finessgeo_umdudp") |>
    select(ident, finessgeodp)
  
  ano_chimio_neo_adju |>
    filter(annee == !!as.character(an)) |>
    left_join(geo_an, by = "ident")
}) |>
  reduce(union_all)

# --- Type d'établissement (dédupliqué par finessgeo + annee) ---
finessgeo_dedup <- tbl_atih("prd_vue_nomgen", "finessgeo") |>
  group_by(finessgeo, annee) |>
  filter(row_number() == 1) |>
  ungroup() |>
  select(finessgeo, annee, categ_pmsi, categ_geo, code_reg, rs, code_com, categ_detail_geo)

# --- Distance patiente - hôpital ---
dist_tbl <- tbl_atih("prd_vue_nomgen", "FINESS_codegeo_DISTANCE_TPS") |>
  select(finess, codegeo, tps_trajet, distance)

rt_adju_finess_distance <- rt_adju_finessGeo |>
  left_join(finessgeo_dedup, by = c("finessgeodp" = "finessgeo", "annee" = "annee")) |>
  left_join(dist_tbl, by = c("finessgeodp" = "finess", "codegeo" = "codegeo")) |>
  compute(name = "rt_adju_finess_distance", temporary = TRUE, overwrite = TRUE)

# --- Indicatrices chirurgicales & in situ ---
adju_ccam <- map(annees_etude, function(an) {
  acte_an <- tbl_atih(schema_mco(an), "acte") |>
    filter(acte %in% !!actes_chir_all) |>
    select(ident, acte)
  
  rt_adju_finess_distance |>
    filter(annee == !!as.character(an)) |>
    select(anonyme, ident, dp, dr) |>
    left_join(acte_an, by = "ident")
}) |>
  reduce(union_all)

indicatrice <- adju_ccam |>
  group_by(anonyme) |>
  summarise(
    curage       = max(if_else(acte %in% !!actes_curage, 1L, 0L), na.rm = TRUE),
    mastectomie  = max(if_else(acte %in% !!actes_mastect, 1L, 0L), na.rm = TRUE),
    tumorectomie = max(if_else(acte %in% !!actes_tumorect, 1L, 0L), na.rm = TRUE),
    insitu       = max(if_else(sql("dp LIKE 'D05%' OR dr LIKE 'D05%'"), 1L, 0L), na.rm = TRUE),
    .groups = "drop"
  )

# --- Indicatrice ganglions (C77) ---
das_C77 <- map(annees_etude, function(an) {
  diag_an <- tbl_atih(schema_mco(an), "diag") |>
    filter(sql("diag LIKE 'C773%'")) |>
    select(ident, diag)
  
  rt_adju_finess_distance |>
    filter(annee == !!as.character(an)) |>
    select(anonyme, ident, dp, dr) |>
    left_join(diag_an, by = "ident")
}) |>
  reduce(union_all)

indicatrice_C77 <- das_C77 |>
  group_by(anonyme) |>
  summarise(
    ganglions = max(
      if_else(sql("diag LIKE 'C77%' OR dr LIKE 'C77%' OR dp LIKE 'C77%'"), 1L, 0L),
      na.rm = TRUE
    ),
    .groups = "drop"
  )

full_indicatrice_C77 <- rt_adju_finess_distance |>
  left_join(indicatrice, by = "anonyme") |>
  left_join(indicatrice_C77, by = "anonyme") |>
  compute(name = "full_indicatrice_C77", temporary = TRUE, overwrite = TRUE)

# --- Liste en sus (médicaments associés aux chimios Z511) ---
ucd_ref <- tbl_atih("prd_vue_nompmsi", "all_ucd_en_sus") |>
  select(code, dci, atc)

sus_chimio_raw <- map(annees_etude, function(an) {
  med_an <- tbl_atih(schema_mco(an), "med") |>
    filter(code != "") |>
    select(ident, code, indication)
  
  full_indicatrice_C77 |>
    filter(annee == !!as.character(an), dp == "Z511") |>
    select(anonyme, ident, dp) |>
    inner_join(med_an, by = "ident") |>
    left_join(ucd_ref, by = "code")
}) |>
  reduce(union_all) |>
  mutate(
    flag_Pertu       = if_else(atc %in% !!atc_pertu, 1L, 0L),
    flag_immuno      = if_else(atc %in% !!atc_immuno, 1L, 0L),
    flag_Trastu      = if_else(atc %in% !!atc_trastu, 1L, 0L),
    flag_BEVACIZUMAB = if_else(atc %in% !!atc_beva, 1L, 0L)
  ) |>
  compute(name = "sus_chimio_raw", temporary = TRUE, overwrite = TRUE)

sus_chimio <- sus_chimio_raw |>
  group_by(anonyme, ident) |>
  summarise(
    flag_Pertu       = max(flag_Pertu, na.rm = TRUE),
    flag_Trastu      = max(flag_Trastu, na.rm = TRUE),
    flag_BEVACIZUMAB = max(flag_BEVACIZUMAB, na.rm = TRUE),
    flag_immuno      = max(flag_immuno, na.rm = TRUE),
    .groups = "drop"
  )

full_indicatrice_sus <- full_indicatrice_C77 |>
  left_join(sus_chimio, by = c("anonyme", "ident"))

# --- Exports CSV (rapatriement en local avec collect()) ---
df_full <- collect(full_indicatrice_sus)
write_csv2(df_full, file.path(dir_export, "adju_incident_2018_2025_S1.csv"))
write_csv2(filter(df_full, annee_incidence == "2018"), file.path(dir_export, "adju_2018.csv"))
write_csv2(filter(df_full, annee_incidence == "2025"), file.path(dir_export, "adju_2025.csv"))

# ==============================================================================
# 6. BASE PATIENTE : 1 LIGNE PAR PATIENTE (1ÈRE RT -> Hippo.csv)
# ==============================================================================

sus_chimio_pat <- sus_chimio_raw |>
  group_by(anonyme) |>
  summarise(
    flag_Pertu       = max(flag_Pertu, na.rm = TRUE),
    flag_Trastu      = max(flag_Trastu, na.rm = TRUE),
    flag_BEVACIZUMAB = max(flag_BEVACIZUMAB, na.rm = TRUE),
    flag_immuno      = max(flag_immuno, na.rm = TRUE),
    .groups = "drop"
  )

hippo_rt <- full_indicatrice_C77 |>
  filter(dp == "Z5101") |>
  left_join(sus_chimio_pat, by = "anonyme") |>
  group_by(anonyme) |>
  mutate(
    NB_RT_Ksein = sum(
      if_else(
        dp == "Z5101" & sql("(dr LIKE '%C50%' OR dr LIKE '%C77%' OR dr LIKE '%D05%')"),
        if_else(coalesce(nbseance, 1L) > 1L, coalesce(nbseance, 1L), 1L),
        1L
      ),
      na.rm = TRUE
    ),
    ganglions = if_else(ganglions == 1L | max(flag_BEVACIZUMAB, na.rm = TRUE) == 1L, 1L, 0L)
  ) |>
  filter(row_number(date_entree) == 1) |>
  ungroup() |>
  select(
    anonyme, finessgeodp, finess, annee_incidence, dp, dr, codegeo, NB_RT_Ksein,
    ghm2, date_incidence, sexe, age, tps_trajet, distance, categ_detail_geo,
    categ_pmsi, rs, code_reg, ganglions, curage, insitu, tumorectomie,
    mastectomie, top_chimio_neo_adjuvante,
    immuno = flag_immuno, Trastu = flag_Trastu, Pertu = flag_Pertu
  )

# Pour Extraire les données : 
# Soit utiliser collect pour avoir la table directement dans l'environnement
# Soit utiliser un CSV pour éviter au programme de tourner à chaque fois sur des données fixes
# Hippo = collect(hippo_rt)
# write_csv2(collect(hippo_rt), file.path(dir_export, "Hippo.csv"))

# ==============================================================================
# 7. PROXY ACCÈS AUX SOINS (CHIRURGIE D'EXÉRÈSE -> chir_proxy_incidence.csv)
# ==============================================================================

meta_ano <- mco_das_long |>
  filter(sql("
    (dp LIKE 'C770%' OR dp LIKE 'C771%' OR dp LIKE 'C772%' OR dp LIKE 'C774%' OR
     dp LIKE 'C775%' OR dp LIKE 'C777%' OR dp LIKE 'C778%' OR dp LIKE 'C779%' OR
     dp LIKE 'C78%'  OR dp LIKE 'C79%'  OR dp LIKE 'C80%')
    OR
    (dr LIKE 'C770%' OR dr LIKE 'C771%' OR dr LIKE 'C772%' OR dr LIKE 'C774%' OR
     dr LIKE 'C775%' OR dr LIKE 'C777%' OR dr LIKE 'C778%' OR dr LIKE 'C779%' OR
     dr LIKE 'C78%'  OR dr LIKE 'C79%'  OR dr LIKE 'C80%')
    OR
    (diag LIKE 'C770%' OR diag LIKE 'C771%' OR diag LIKE 'C772%' OR diag LIKE 'C774%' OR
     diag LIKE 'C775%' OR diag LIKE 'C777%' OR diag LIKE 'C778%' OR diag LIKE 'C779%' OR
     diag LIKE 'C78%' OR diag LIKE 'C79%' OR diag LIKE 'C80%')
  ")) |>
  distinct(anonyme)

mco_chir_neo <- mco_fixe_long |>
  inner_join(anti_join(chir_ano, meta_ano, by = "anonyme"), by = "anonyme") |>
  filter(sql("dp LIKE 'Z511%' OR ghm2 LIKE '__C%'")) |>
  select(
    anonyme, ident, finess, codegeo, dp, dr, ghm2, ghs, date_entree,
    date_sortie, age, nbacte, sexe, annee_incidence, date_incidence, annee
  )

chir_ano_ccam <- map(annees_etude, function(an) {
  acte_an <- tbl_atih(schema_mco(an), "acte") |>
    select(ident, acte)
  
  mco_chir_neo |>
    filter(annee == !!as.character(an)) |>
    left_join(acte_an, by = "ident")
}) |>
  reduce(union_all) |>
  mutate(chir = if_else(acte %in% !!actes_chir_all, 1L, 0L))

indicatrice_proxy <- chir_ano_ccam |>
  group_by(anonyme) |>
  summarise(
    curage       = max(if_else(acte %in% !!actes_curage, 1L, 0L), na.rm = TRUE),
    mastectomie  = max(if_else(acte %in% !!actes_mastect, 1L, 0L), na.rm = TRUE),
    tumorectomie = max(if_else(acte %in% !!actes_tumorect, 1L, 0L), na.rm = TRUE),
    .groups = "drop"
  )

chir_distinct <- chir_ano_ccam |>
  filter(chir == 1L) |>
  left_join(indicatrice_proxy, by = "anonyme") |>
  group_by(anonyme) |>
  filter(row_number(date_entree) == 1) |>
  ungroup()

chir_proxy_incidence_finess <- map(annees_etude, function(an) {
  geo_an <- tbl_atih(schema_mco(an), "finessgeo_umdudp") |>
    select(ident, finessgeodp)
  
  chir_distinct |>
    filter(annee == !!as.character(an)) |>
    left_join(geo_an, by = "ident")
}) |>
  reduce(union_all) |>
  left_join(finessgeo_dedup, by = c("finessgeodp" = "finessgeo", "annee" = "annee"))

write_csv2(collect(chir_proxy_incidence_finess), file.path(dir_export, "chir_proxy_incidence.csv"))

# ==============================================================================
# 8. EXTRACTION SAE (SAE.csv)
# ==============================================================================

sae_df <- tbl_atih("SAE24STA", "CANCERO_2024R") |>
  filter(CANCERO_A2 == 1, CANCERO_A14 > 0) |>
  left_join(
    finessgeo_dedup |> filter(annee == !!annee_sae),
    by = c("FI" = "finessgeo")
  ) |>
  select(
    CANCERO_A4, CANCERO_A2, CANCERO_A14, CANCERO_A15, CANCERO_A12,
    CANCERO_D19, CANCERO_E19, FI, FI_EJ,
    categ_pmsi, categ_geo, code_reg, rs, code_com, categ_detail_geo, annee
  )

write_csv2(collect(sae_df), file.path(dir_export, "SAE.csv"))


dbDisconnect(conn = con)
