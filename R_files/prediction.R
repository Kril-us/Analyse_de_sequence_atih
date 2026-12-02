# modèle hiérarchique de régression

cc <- Hippo %>%
  select(c(
    region,
    taille_centre,
    NB_RT_Ksein,
    GROUPE_NB_RTsein_moyen,
    semestre_incidence,
    finessGeoDP,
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
    distance
  )) |>
  mutate(
    macro_region = case_when(
      region %in% c("Ile_de_France") ~ "Ile-de-France",
      region %in%
        c(
          "Bretagne",
          "Normandie",
          "Pays_Loire",
          "Centre_Val_Loire"
        ) ~ "Nord-Ouest",
      region %in%
        c(
          "Hauts_de_France",
          "Grand_Est",
          "Bourgogne_Franche_Comte"
        ) ~ "Nord-Est",
      region %in% c("Nouvelle_Aquitaine", "Occitanie") ~ "Sud-Ouest",
      region %in% c("PACA", "Corse", "Auvergne_Rhone_Alpes") ~ "Sud-Est",
      region %in% c("DROM_COM") ~ "DROM-COM",
      TRUE ~ "Autre"
    )
  ) |>
  mutate(
    tech_RT = if_else(
      tech_RT == "Autre / Non spécifique" | tech_RT =="Non classé",
      "RT 3D",
      tech_RT
    ),
    age = case_when(
      age <= 50 ~ "<51",
      age > 50 & age < 70 ~ "50 - 70",
      age > 69 ~ "> 69"
    ),
    tps_min = case_when(
      tps_min < 20 ~ "court(<20)",
      tps_min >= 20 & tps_min < 40 ~ "moyen(20-40)",
      tps_min >= 40 ~ "long(>40)"
    ),
    tps_min_2 = case_when(
      tps_min_2 < 20 ~ "<40 minutes",
      tps_min_2 >= 40 ~ ">40 minutes"
    ),
    distance = case_when(
      distance < 20 ~ "<8km",
      distance >= 20 & distance < 40 ~ "moyen(20-40)",
      distance >= 40 ~ "long(>40)"
    ),
    type_chirurgie = case_when(
      tumorectomie == 1 & mastectomie == 1 ~ "Les deux",
      tumorectomie == 0 & mastectomie == 1 ~ "Mastectomie",
      tumorectomie == 1 & mastectomie == 0 ~ "Tumorectomie",
      tumorectomie == 0 & mastectomie == 0 ~ "Aucune"
    ),
    type_chirurgie = factor(
      type_chirurgie, levels = c(
        "Tumorectomie","Mastectomie", "Les deux", "Aucune"
      )
    ),
    curage = case_when(
      curage == 0 ~ "Absence",
      curage == 1 ~ "curage"
    ),
    top_chimio_neo_adjuvante = case_when(
      top_chimio_neo_adjuvante == 1 ~ "oui",
      top_chimio_neo_adjuvante == 0 ~ "non"
    )
  ) |>
  filter(
    (semestre_incidence == "2025-S1" | semestre_incidence == "2024-S2") &
      tech_RT != "Curiethérapie"
  ) |>
  mutate(
    prt = if_else(NB_RT_Ksein < 25, 1, 0)
  )


# modele_nul <- glmer(
#   prt ~ (1 | finessGeoDP),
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
  prt ~ tech_RT +
    categ_pmsi +
    age +
    tps_min +
    type_cancer +
    # curage + -> trop de curage pour qu'il y ait 
    type_chirurgie +
    top_chimio_neo_adjuvante +
    # indice d'accès au soin
    (1 | finessGeoDP),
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
    age ~ "Classe d'âge",
    tps_min ~ "Temps de trajet",
    type_cancer ~ "Type de cancer",
    type_chirurgie ~ "Chirurgie",
    top_chimio_neo_adjuvante ~ "Chimio néo-adjuvante"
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

# Afficher dans RStudio
tableau

saveRDS(tableau, "rapport_evo_schema/tableau/reg_hierarchique.rds")

# 3. Exportation pour ta présentation (choisis l'une des deux options)
# Option A : Tableau PowerPoint natif et modifiable (recommandé)
as_flex_table(tableau) |>
  flextable::save_as_pptx(path = "rapport_evo_schema/tableau/reg_hierarchique.png")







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





## log regression ----



log_etab_ultra <- log_etab |>
  filter(
    semestre_incidence == "2025-S1" &
      GROUPE_NB_RTsein_moyen %in% c("normo (25-27)", "normo + boost (28-34)")
  )
# 3. Ajustement de la régression logistique
modele_log <- glm(
  bin_seuil ~ type_etab + taille_centre,
  data = log_etab_ultra,
  family = binomial(link = "logit")
)

# 4. Diagnostic : Vérification de la colinéarité (VIF)
# Une valeur > 5 (ou 10) alerte sur une forte redondance entre covariables
vif(modele_log)

# 5. Extraction rapide des Odds Ratios et p-values (format tableau brut)
resultats_or <- tidy(modele_log, exponentiate = TRUE, conf.int = TRUE)
print(resultats_or)

# 6. Tableau prêt pour publication / rapport médical avec gtsummary
tableau_final <- tbl_regression(modele_log, exponentiate = TRUE) %>%
  add_global_p() %>% # p-value globale pour chaque variable catégorielle
  bold_p(t = 0.05) %>% # met en gras les résultats significatifs
  bold_labels()

tableau_final


# Régression simple ou multiple
modele <- lm(NB_RT_Ksein ~ region + taille_centre + type_etab, data = Hippo)
summary(modele)

modele_log <- glm(NB_RT_Ksein ~ region + type_etab, data = Hippo)
summary(modele_log)
