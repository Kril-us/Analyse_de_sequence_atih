# modèle hiérarchique de régression

cc <- Hippo %>%
  select(c(
    region,
    type_etab,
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
    curage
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
      tech_RT == "Autre / Non spécifique",
      "IMRT / RCMI",
      tech_RT
    ),
    age = case_when(
      age <= 50 ~ "jeune",
      age > 50 & age < 70 ~ "mi-agée",
      age > 69 ~ "agée"
    ),
    tps_min = case_when(
      tps_min < 20 ~ "court",
      tps_min >= 20 & tps_min < 40 ~ "moyen",
      tps_min >= 40 ~ "long"
    )
  ) |>
  filter(
    (semestre_incidence == "2025-S1" | semestre_incidence == "2024-S2") &
      tech_RT != "Curiethérapie"
  ) |>
  mutate(
    prt = if_else(NB_RT_Ksein < 25, 1, 0),
    .by = c(semestre_incidence, finessGeoDP)
  )


modele_nul <- glmer(
  prt ~ (1 | finessGeoDP),
  data = cc,
  family = binomial(link = "logit")
)
summary(modele_nul)

# Calcul de l'ICC (approximation par la variance de la distribution logistique : pi^2 / 3 $\approx$ 3.29)
# var_u est la variance de l'effet aléatoire des établissements
var_u <- as.numeric(VarCorr(modele_nul)$etablissement_id)
icc <- var_u / (var_u + (pi^2 / 3))
print(paste("ICC :", round(icc, 3)))


modele_complet <- glmer(
  prt ~ tech_RT +
    categ_pmsi +
    age +
    tps_min +
    type_cancer +
    curage +
    # type de chir sas (mastec, tumorec) +
    # indice d'accès au soin
    (1 | finessGeoDP),
  data = cc,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

summary(modele_complet)


# préparation des pourcentages par étab  et quel seuil utiliser
cc <- Hippo %>%
  select(c(
    region,
    type_etab,
    taille_centre,
    NB_RT_Ksein,
    GROUPE_NB_RTsein_moyen,
    semestre_incidence,
    finess,
    anonyme
  )) |>
  filter(semestre_incidence == "2022-S1") |>
  mutate(
    prt = if_else(
      sum(NB_RT_Ksein > 0) > 0,
      sum(NB_RT_Ksein < 25) / sum(NB_RT_Ksein >= 0),
      0
    ),
    .by = c(semestre_incidence, finess),
    bin_seuil = as.numeric(if_else(prt > 0.9, 1, 0))
  )

log_etab <- Hippo %>%
  select(c(
    region,
    type_etab,
    taille_centre,
    NB_RT_Ksein,
    GROUPE_NB_RTsein_moyen,
    semestre_incidence,
    finess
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
  ) %>%
  summarise(
    type_etab = first(type_etab),
    taille_centre = first(taille_centre),
    macro_region = first(macro_region),
    NB_RT_Ksein = first(NB_RT_Ksein),
    GROUPE_NB_RTsein_moyen = first(GROUPE_NB_RTsein_moyen),
    schema_court = sum(NB_RT_Ksein < 25) / sum(NB_RT_Ksein > 0),
    bin_seuil = if_else(schema_court > 0.7, 1, 0),
    .by = c(semestre_incidence, finess)
  )
# complete(semestre_incidence, GROUPE_NB_RTsein_moyen,finess, fill = list(total_rt = 0)) %>%
# mutate(
#   pourcent = total_rt/sum(total_rt),
#   schema_court = sum(NB_RT_Ksein<24)/sum(total_rt),
#   .by = c(semestre_incidence, finess)
# ) |>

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

log_etab$bin_seuil <- as.factor(df$bin_seuil)
log_etab$type_etab <- as.factor(df$type_etab)
log_etab$taille_centre <- as.factor(df$taille_centre)
log_etab$region <- as.factor(df$region)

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
