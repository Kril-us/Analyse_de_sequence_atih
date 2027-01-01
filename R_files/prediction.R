# modèle hiérarchique de régression

cc <- Hippo %>%
  select(c(
    region,
    taille_centre,
    NB_RT_Ksein,
    GROUPE_NB_RTsein_moyen,
    semestre_incidence,
    finessgeodp,
    anonyme,
    tech_RT,
    age,
    categ_pmsi,
    type_cancer,
    tps_min,
    curage,
    mastectomie,
    tumorectomie,
    top_chimio_neo_adjuvante,
    distance,
    region_ancienne,
    immuno,
    Trastu
  )) |>
  mutate(
    immuno = if_else(immuno ==1,"Immuno","absence", missing="absence"),
    Trastu = if_else(Trastu ==1,"HER2+","absence", missing="absence"),
    tech_RT = if_else(tech_RT == "Autre / Non spécifique" | tech_RT =="Non classé","RT 3D",tech_RT, missing = "RT 3D"),
    age = case_when(
      age <= 50 ~ "<51",
      age > 50 & age < 70 ~ "50 - 70",
      age > 69 ~ "> 69",
      TRUE ~ "50 - 70"
    ),
    tps_min_1 = case_when(
      tps_min < 20 ~ "court(<20)",
      tps_min >= 20 & tps_min < 40 ~ "moyen(20-40)",
      tps_min >= 40 ~ "long(>40)",
      TRUE ~ "court(<20)"
    ),
    tps_min_2 = case_when(
      tps_min < 40 ~ "<40 minutes",
      tps_min >= 40 ~ ">40 minutes",
      TRUE ~ "<40 minutes"
    ),
    distance = case_when(
      distance < 20 ~ "<20km",
      distance >= 20 & distance < 40 ~ "20-40km",
      distance >= 40 ~ ">40km",
      TRUE ~ "20-40km"
    ),
    type_chirurgie = case_when(
      tumorectomie == 1 & mastectomie == 1 ~ "Les deux",
      tumorectomie == 0 & mastectomie == 1 ~ "Mastectomie",
      tumorectomie == 1 & mastectomie == 0 ~ "Tumorectomie",
      tumorectomie == 0 & mastectomie == 0 ~ "Aucune",
      TRUE ~ "Aucune"
    ),
    type_chirurgie = factor(type_chirurgie, levels = c("Tumorectomie","Mastectomie", "Les deux", "Aucune" )),
    curage = case_when(
      curage == 0 ~ "Absence",
      curage == 1 ~ "curage",
      TRUE ~ "Absence"
    ),
    top_chimio_neo_adjuvante = case_when(
      top_chimio_neo_adjuvante == 1 ~ "oui",
      top_chimio_neo_adjuvante == 0 ~ "non"
    )
  ) |>
  filter((semestre_incidence == "2025-S1" | semestre_incidence == "2024-S2") &tech_RT != "Curiethérapie") |>
  mutate(
    prt = if_else(NB_RT_Ksein < 25, 1, 0),
    prt_15 = if_else(NB_RT_Ksein < 16, 1, 0),
    prt_ultra = if_else(NB_RT_Ksein == 5, 1, 0),
    prt_hypo = if_else(NB_RT_Ksein < 25 & NB_RT_Ksein > 13, 1, 0)
) 
# |>
#   merge(donnees_carte[c("region_ancienne","densite_rt")], by.x = "region_ancienne", by.y = "region_ancienne") |> 
#   mutate(
#     densite_rt_label = case_when(
#       densite_rt<1.5 ~ "<1.5 radiothérapeutes/100k femmes", 
#       densite_rt>1.5 ~ ">1.5 radiothérapeutes/100k femmes"
#     ) 
#   )

# modele_nul <- glmer(
#   prt ~ (1 | finessgeodp),
#   data = cc,
#   family = binomial(link = "logit")
# )
# summary(modele_nul)

# Calcul de l'ICC (approximation par la variance de la distribution logistique : pi^2 / 3 $\approx$ 3.29)
# var_u est la variance de l'effet aléatoire des établissements
# var_u <- as.numeric(VarCorr(modele_nul)$etablissement_id)
# icc <- var_u / (var_u + (pi^2 / 3))
# print(paste("ICC :", round(icc, 3)))


modele_complet <- glmer(
  prt ~ 
    # densite_rt_label + # indice d'accès au soin
    immuno +
    Trastu +
    #tps_min_2 +
    # curage + -> trop de curage pour qu'il y ait 
    tech_RT +
    categ_pmsi +
    age +
    distance +
    type_cancer +
    type_chirurgie +
    top_chimio_neo_adjuvante +
    (1 | finessgeodp),
  data = cc,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

summary(modele_complet)





## Mise en forme du resultat

# 1. Calcul de l'ICC (part de la variabilité expliquée par l'effet centre)
var_centre <- as.data.frame(VarCorr(modele_complet))$vcov[1]
icc <- round(var_centre / (var_centre + (pi^2 / 3)) * 100, 1)

# 2. Création du tableau complet
tableau <- tbl_regression(
  modele_complet,
  exponentiate = TRUE, # Indispensable : passe des log-odds aux Odds Ratios
  # Wald évite que R ne mette plusieurs minutes à calculer les IC sur 23 165 lignes
  tidy_fun = \(x, ...) broom.mixed::tidy(x, effects = "fixed", conf.method = "Wald", ...),
  label = list(
    tech_RT ~ "Technique de RT",
    categ_pmsi ~ "Statut de l'établissement",
    age ~ "Age",
    distance ~ "distance (km)",
    # tps_min ~ "Temps de trajet",
    type_cancer ~ "Type de cancer",
    type_chirurgie ~ "Chirurgie",
    top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante",
    immuno ~ "Immunothérapie",
    Trastu ~ "Trastuzumab"
  )
) |>
  bold_p(t = 0.05) |>          # Met en gras les p-values significatives
  bold_labels() |>             # Met en gras les noms de variables
  modify_header(
    label = "**Facteur explicatif**",
    estimate = "**OR**",
    ci = "**IC 95 %**",
    p.value = "**p-value**"
  ) |>
  modify_caption("**Facteurs associés au recours au schéma court (< 25 séances)**") |>
  modify_source_note(
    paste0(
      "Modèle mixte logistique (N = ", format(nobs(modele_complet), big.mark = " "),
      " patientes, 84 établissements). Variance inter-centres = ", round(var_centre, 2),
      " (Effet centre / ICC = ", icc, " %)."
    )
  )


saveRDS(tableau, "rapport_evo_schema/tableau/reg_hierarchique.rds")








############## 2025-S1 ultra ############
#  semestre_incidence              GROUPE_NB_RTsein_moyen       finess       type_etab                   taille_centre                  region      total_rt         pourcent
#  2025-S1:63         exceptions (<5,6-13,>34): 0         Length   :63   Length   :63   Très petit centre (< 50): 9    Auvergne_Rhone_Alpes:11   Min.   :  1.00   Min.   :0.006803
#  2018-S1: 0         ultra (5)               :63         N.unique :63   N.unique : 3   Petit centre (50 - 150) :30    Ile_de_France       : 9   1st Qu.:  3.50   1st Qu.:0.047631
#  2018-S2: 0         hypo modéré (14-16)     : 0         N.blank  : 0   N.blank  : 0   Centre moyen (150 - 240):17    Grand_Est           : 7   Median : 11.00   Median :0.099526
#  2019-S1: 0         hypo + boost (17-24)    : 0         Min.nchar: 9   Min.nchar: 4   Gros centre (>= 240)    : 7    Nouvelle_Aquitaine  : 7   Mean   : 25.29   Mean   :0.170836
#  2019-S2: 0         normo (25-27)           : 0         Max.nchar: 9   Max.nchar: 5                                  PACA                : 5   3rd Qu.: 34.50   3rd Qu.:0.274948
#  2020-S1: 0         normo + boost (28-34)   : 0                                                                      Hauts_de_France     : 4   Max.   :171.00   Max.   :0.733333
#  (Other): 0                                                                                                          (Other)             :20
############## 2018-S1 ultra ############

#  semestre_incidence              GROUPE_NB_RTsein_moyen       finess       type_etab                   taille_centre                     region     total_rt       pourcent
#  2018-S1:30         exceptions (<5,6-13,>34): 0         Length   :30   Length   :30   Très petit centre (< 50): 3    Auvergne_Rhone_Alpes   :6   Min.   : 1.0   Min.   :0.004587
#  2018-S2: 0         ultra (5)               :30         N.unique :30   N.unique : 3   Petit centre (50 - 150) :13    Grand_Est              :4   1st Qu.: 1.0   1st Qu.:0.008147
#  2019-S1: 0         hypo modéré (14-16)     : 0         N.blank  : 0   N.blank  : 0   Centre moyen (150 - 240): 9    Bourgogne_Franche_Comte:3   Median : 2.0   Median :0.018588
#  2019-S2: 0         hypo + boost (17-24)    : 0         Min.nchar: 9   Min.nchar: 4   Gros centre (>= 240)    : 5    Nouvelle_Aquitaine     :3   Mean   : 2.9   Mean   :0.023504
#  2020-S1: 0         normo (25-27)           : 0         Max.nchar: 9   Max.nchar: 5                                  Occitanie              :3   3rd Qu.: 3.0   3rd Qu.:0.029121
#  2020-S2: 0         normo + boost (28-34)   : 0                                                                      Pays_Loire             :3   Max.   :11.0   Max.   :0.100000
#  (Other): 0                                                                                                          (Other)                :8


modele_complet_hypo <- glmer(
  prt_hypo ~ 
    # densite_rt_label + # indice d'accès au soin
    immuno +
    Trastu +
    #tps_min_2 +
    # curage + -> trop de curage pour qu'il y ait 
    tech_RT +
    categ_pmsi +
    age +
    distance +
    type_cancer +
    type_chirurgie +
    top_chimio_neo_adjuvante +
    (1 | finessgeodp),
  data = cc,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

summary(modele_complet_hypo)



## Mise en forme du resultat

# 1. Calcul de l'ICC (part de la variabilité expliquée par l'effet centre)
var_centre <- as.data.frame(VarCorr(modele_complet_hypo))$vcov[1]
icc <- round(var_centre / (var_centre + (pi^2 / 3)) * 100, 1)

# 2. Création du tableau complet
tableau <- tbl_regression(
  modele_complet_hypo,
  exponentiate = TRUE, # Indispensable : passe des log-odds aux Odds Ratios
  # Wald évite que R ne mette plusieurs minutes à calculer les IC sur 23 165 lignes
  tidy_fun = \(x, ...) broom.mixed::tidy(x, effects = "fixed", conf.method = "Wald", ...),
  label = list(
    tech_RT ~ "Technique de RT",
    categ_pmsi ~ "Statut de l'établissement",
    age ~ "Age",
    distance ~ "distance (km)",
    # tps_min ~ "Temps de trajet",
    type_cancer ~ "Type de cancer",
    type_chirurgie ~ "Chirurgie",
    top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante",
    immuno ~ "Immunothérapie",
    Trastu ~ "Trastuzumab"
  )
) |>
  bold_p(t = 0.05) |>          # Met en gras les p-values significatives
  bold_labels() |>             # Met en gras les noms de variables
  modify_header(
    label = "**Facteur explicatif**",
    estimate = "**OR**",
    ci = "**IC 95 %**",
    p.value = "**p-value**"
  ) |>
  modify_caption("**Facteurs associés au recours au schéma ultra court (5 séances)**") |>
  modify_source_note(
    paste0(
      "Modèle mixte logistique (N = ", format(nobs(modele_complet_hypo), big.mark = " "),
      " patientes, 84 établissements). Variance inter-centres = ", round(var_centre, 2),
      " (Effet centre / ICC = ", icc, " %)."
    )
  )


saveRDS(tableau, "rapport_evo_schema/tableau/reg_hierarchique_hypo.rds")



modele_complet_ultra <- glmer(
  prt_ultra ~ 
    # densite_rt_label + # indice d'accès au soin
    immuno +
    Trastu +
    #tps_min_2 +
    # curage + -> trop de curage pour qu'il y ait 
    tech_RT +
    categ_pmsi +
    age +
    distance +
    type_cancer +
    type_chirurgie +
    top_chimio_neo_adjuvante +
    (1 | finessgeodp),
  data = cc,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

summary(modele_complet_ultra)




## Mise en forme du resultat

# 1. Calcul de l'ICC (part de la variabilité expliquée par l'effet centre)
var_centre <- as.data.frame(VarCorr(modele_complet_ultra))$vcov[1]
icc <- round(var_centre / (var_centre + (pi^2 / 3)) * 100, 1)

# 2. Création du tableau complet
tableau <- tbl_regression(
  modele_complet_ultra,
  exponentiate = TRUE, # Indispensable : passe des log-odds aux Odds Ratios
  # Wald évite que R ne mette plusieurs minutes à calculer les IC sur 23 165 lignes
  tidy_fun = \(x, ...) broom.mixed::tidy(x, effects = "fixed", conf.method = "Wald", ...),
  label = list(
    tech_RT ~ "Technique de RT",
    categ_pmsi ~ "Statut de l'établissement",
    age ~ "Age",
    distance ~ "distance (km)",
    # tps_min ~ "Temps de trajet",
    type_cancer ~ "Type de cancer",
    type_chirurgie ~ "Chirurgie",
    top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante",
    immuno ~ "Immunothérapie",
    Trastu ~ "Trastuzumab"
  )
) |>
  bold_p(t = 0.05) |>          # Met en gras les p-values significatives
  bold_labels() |>             # Met en gras les noms de variables
  modify_header(
    label = "**Facteur explicatif**",
    estimate = "**OR**",
    ci = "**IC 95 %**",
    p.value = "**p-value**"
  ) |>
  modify_caption("**Facteurs associés au recours au schéma ultra court (5 séances)**") |>
  modify_source_note(
    paste0(
      "Modèle mixte logistique (N = ", format(nobs(modele_complet_ultra), big.mark = " "),
      " patientes, 84 établissements). Variance inter-centres = ", round(var_centre, 2),
      " (Effet centre / ICC = ", icc, " %)."
    )
  )


saveRDS(tableau, "rapport_evo_schema/tableau/reg_hierarchique_ultra.rds")



modele_complet_15 <- glmer(
  prt_15 ~ 
    # densite_rt_label + # indice d'accès au soin
    immuno +
    Trastu +
    #tps_min_2 +
    # curage + -> trop de curage pour qu'il y ait 
    tech_RT +
    categ_pmsi +
    age +
    distance +
    type_cancer +
    type_chirurgie +
    top_chimio_neo_adjuvante +
    (1 | finessgeodp),
  data = cc,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

summary(modele_complet_15)




## Mise en forme du resultat

# 1. Calcul de l'ICC (part de la variabilité expliquée par l'effet centre)
var_centre <- as.data.frame(VarCorr(modele_complet_15))$vcov[1]
icc <- round(var_centre / (var_centre + (pi^2 / 3)) * 100, 1)

# 2. Création du tableau complet
tableau <- tbl_regression(
  modele_complet_15,
  exponentiate = TRUE, # Indispensable : passe des log-odds aux Odds Ratios
  # Wald évite que R ne mette plusieurs minutes à calculer les IC sur 23 165 lignes
  tidy_fun = \(x, ...) broom.mixed::tidy(x, effects = "fixed", conf.method = "Wald", ...),
  label = list(
    tech_RT ~ "Technique de RT",
    categ_pmsi ~ "Statut de l'établissement",
    age ~ "Age",
    distance ~ "distance (km)",
    # tps_min ~ "Temps de trajet",
    type_cancer ~ "Type de cancer",
    type_chirurgie ~ "Chirurgie",
    top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante",
    immuno ~ "Immunothérapie",
    Trastu ~ "Trastuzumab"
  )
) |>
  bold_p(t = 0.05) |>          # Met en gras les p-values significatives
  bold_labels() |>             # Met en gras les noms de variables
  modify_header(
    label = "**Facteur explicatif**",
    estimate = "**OR**",
    ci = "**IC 95 %**",
    p.value = "**p-value**"
  ) |>
  modify_caption("**Facteurs associés au recours au schéma ultra court (5 séances)**") |>
  modify_source_note(
    paste0(
      "Modèle mixte logistique (N = ", format(nobs(modele_complet_15), big.mark = " "),
      " patientes, 84 établissements). Variance inter-centres = ", round(var_centre, 2),
      " (Effet centre / ICC = ", icc, " %)."
    )
  )


saveRDS(tableau, "rapport_evo_schema/tableau/reg_hierarchique_15.rds")





# Tableau compraison ultra et hypo

# 1. Calcul des variances et ICC pour les deux modèles
var_court <- as.data.frame(VarCorr(modele_complet_hypo))$vcov[1]
icc_court <- round(var_court / (var_court + (pi^2 / 3)) * 100, 1)

var_ultra <- as.data.frame(VarCorr(modele_complet_ultra))$vcov[1]
icc_ultra <- round(var_ultra / (var_ultra + (pi^2 / 3)) * 100, 1)

# 2. Étiquettes communes aux deux modèles
etiquettes <- list(
  tech_RT ~ "Technique de RT",
  categ_pmsi ~ "Statut de l'établissement",
  age ~ "Âge",
  distance ~ "Distance (km)",
  type_cancer ~ "Type de cancer",
  type_chirurgie ~ "Chirurgie",
  top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante",
  immuno ~ "Immunothérapie",
  Trastu ~ "Trastuzumab"
)

# Petite fonction interne pour éviter de dupliquer les options
creer_tbl <- function(modele) {
  tbl_regression(
    modele,
    exponentiate = TRUE,
    tidy_fun = \(x, ...) broom.mixed::tidy(x, effects = "fixed", conf.method = "Wald", ...),
    label = etiquettes
  ) |>
    bold_p(t = 0.05) |>
    bold_labels() |>
    modify_header(
      label = "**Facteur explicatif**",
      estimate = "**OR**",
      ci = "**IC 95 %**",
      p.value = "**p-value**"
    )
}

# 3. Création des deux tableaux individuels
tbl_court <- creer_tbl(modele_complet_hypo)
tbl_ultra <- creer_tbl(modele_complet_ultra)

# 4. Fusion côte à côte
tableau_comparatif <- tbl_merge(
  tbls = list(tbl_court, tbl_ultra),
  tab_spanner = c(
    "**Schéma hypo-fractionné (14 à 24 séances)**",
    "**Schéma ultra-court (5 séances)**"
  )
) |>
  modify_caption("**Facteurs associés au recours aux schémas hypofractionnés**") |>
  modify_source_note(
    paste0(
      "Modèles mixtes logistiques (N = ", format(nobs(modele_complet), big.mark = " "),
      " patientes, ", ngrps(modele_complet)[[1]], " établissements). ",
      "Effet centre (ICC) : ", icc_court, " % (Var = ", round(var_court, 2), ") pour le schéma hypo-fractionné ; ",
      icc_ultra, " % (Var = ", round(var_ultra, 2), ") pour le schéma ultra-court."
    )
  )

# 5. Sauvegarde pour Quarto
saveRDS(tableau_comparatif, "rapport_evo_schema/tableau/reg_hierarchique_comparatif.rds")
