






cc = Hippo_2018 |> filter(dp %in% c("C78%","C79%","C80%") | (dr %in% c("C78%","C79%","C80%")))


Hippo_cc <- read.csv("Data/adju_2018.csv", sep=";")

Hippo_pure = read.csv("Data/Hippo.csv", sep=";")
glimpse(Hippo_pure)

cc <- Hippo_2018 |>filter( mois_incidence == "2018-7" & NB_RT_Ksein <40) |> 
  group_by(anonyme,date_entree,dp) |> 
  filter(n()>1)



# Les 25 établissement qui ont le plus de patientes au S1 2024
top_25_taille_etab <- Hippo %>% filter(vol_semestre_centre>50 & semestre_incidence == "2024-S2") %>%
  # Décompte des patientes par année, taille et schéma de RT
  count(semestre_incidence, finess,type_etab, name = "nb_patientes") 
  



test <- Hippo %>% select(finess, dep, NB_RT_Ksein, annee_incidence) %>% 
  filter(NB_RT_Ksein <4 & annee_incidence == 2024) %>% 
  summarise(.by = finess, count = sum(NB_RT_Ksein))


# Hôpitaux qui code les séance RT par bloque de séance : une ligne peut donner le nombr entier de séance de RT ou une partie
test <-Hippocampe %>% select(finess, nbSeance, anonyme, NB_RT_Ksein, dp) %>%  
  filter(dp == "Z5101" & nbSeance>1) %>% 
  summarise(.by = anonyme, 
            nbSeance = first(nbSeance),
            finess = first(finess),
            NB_RT_Ksein = first(NB_RT_Ksein)
            ) %>% 
  summarise(.by = finess,
            count = sum(NB_RT_Ksein>0))


test <- Hippocampe %>% select(finess, NB_RT_Ksein, annee_incidence) %>% 
  filter(NB_RT_Ksein <4 & annee_incidence == 2024) %>% 
  summarise(.by = finess, count = sum(NB_RT_Ksein))


# le pic bizarre de 2021 des ESPIC
test <- Hippo %>% filter(type_etab =="ESPIC" &  NB_RT_Ksein <4) %>% count(finess,NB_RT_Ksein)














Hippo <- Hippocampe[,c("anonyme","finess","annee_incidence","NB_RT_Ksein","GROUPE_NB_RT_Ksein"), drop = FALSE]



DF=data.frame(X=c(1,4,6,3,1,1,5,2))
Dico=list(X=c(1,2,3,4,5),Y=c('A','Y','C','K','U'))
DF$Y <- Dico[Dico[['X']]==DF$X,'Y']



DF$Y <- Dico$Y[match(DF$X, Dico$X, nomatch = NA)]

Hippocampe$region <- regions_departements$dep[match(Hippocampe$dep,regions_departements$region, nomatch = NA)]






Hippo <- Hippocampe %>% 
  summarise(
  t0_prep = min(date_entree[dp == "Z5100" & (grepl("C50",dr) | grepl("D05",dr) | grepl("C77",dr))], na.rm = TRUE),
  t0_rt = min(date_entree[dp == "Z5101" & (grepl("C50",dr) | grepl("D05",dr) | grepl("C77",dr))], na.rm = TRUE),
  t0_chir = min(date_entree[grepl("^[0-9]{2}C", ghm2)], na.rm = TRUE),
  t_max_rt = max(date_entree[dp == "Z5101" & (grepl("C50",dr) | grepl("D05",dr) | grepl("C77",dr))], na.rm = TRUE),
  delay_prep = as.numeric(difftime(t_max_rt, t0_prep, units = "days")),
  delay_rt = as.numeric(difftime(t_max_rt, t0_rt, units = "days")),
  delay_chir = as.numeric(difftime(t_max_rt, t0_chir, units = "days")),
  prep_1strt = as.numeric(difftime(t0_rt, t0_prep, units = "days")),
  .by = anonyme
    )



n_distinct(Hippocampe$anonyme,Hippocampe$ident)
n_distinct(Hippocampe$anonyme)





Hippocampe %>% summarise(.by = anonyme, moyenne_chir_par_patiente = sum(nb_actes_chir)) %>% filter(moyenne_chir_par_patiente > 1)





meta <- Hippocampe %>% 
  filter(!anonyme %in% metastase)




compter_actes_seance(liste_actes = mes_actes_chir, col_name = "nb_actes_chir")



# limiter le délai entre l'incidence du cancer et une fin potentielle du premier traitement (3 ans, 2ans, 1 an... ?)

Hippocampe <- Hippocampe %>% 
  mutate(
    t0_cancer = min(date_entree[grepl("C50|D05",dp) | grepl("C50|D05",dr)]),
    delay_incidence = as.numeric(difftime(date_entree, t0_cancer, units = "days")),
    .by = anonyme
  ) %>% 
  filter(delay_incidence < 1.5*365)


# exclure les métastase pdt le traitement
# metastase <-  Hippocampe %>% filter( dp == "Z5101" & grepl("^C79|C78|C80",dr) ) %>% 
#   pull(anonyme) %>% 
#   unique



# Exclure les chimio néo-adjuvante


Hippocampe <- Hippocampe %>% 
  mutate(
    t0_chir = min(date_entree[nb_actes_chir > 0], na.rm = TRUE),
    min_chimio = min(date_entree[dp == "Z511" & (grepl("C50|D05|C77",dr))], na.rm = TRUE),
    chir_to_chimio = as.numeric(difftime(min_chimio,t0_chir, units = "days")),
    .by = anonyme
  ) %>% 
  filter(chir_to_chimio>0)






Hippocampe %>% unique(anonyme )
glimpse(Hypo)
summary(as.factor(Hippocampe$anonyme), sort = F)







dup <- Hippocampe [duplicated(Hippocampe$ident, Hippocampe$dp, Hippocampe$dr),]


dup_unique <- Hippocampe[,"ident"] %>% distinct()

