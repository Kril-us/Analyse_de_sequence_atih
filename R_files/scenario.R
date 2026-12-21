# SCENARIO UTILISES----

## SCENARIO peu d'états----
### SCENARIO trans : ----

#### 2018 ---- 
# 9 clusters
session_trans_2018_court <- Hippo_2018 |> filter(semestre_incidence == "2018-S1" ) %>% 
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = T, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 8, seq_distance ="OMstran", otto = 0.5)


print(session_trans_2018_court$plots$seq)
print(session_trans_2018_court$plots$rt_count)
print(session_trans_2018_court$plots$sil)
plot(as.dendrogram(session_trans_2018_court$plots$dendo), leaflab="none")
plot(sort(session_trans_2018_court$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  session_trans_2018_court$seq_obj,
  group = session_trans_2018_court$clusters$cluster,
  # sortv = session_trans_2025$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)


#### 2025 ----
# 7 clusters
session_trans_2025_court <- Hippo_2025 |> filter(semestre_incidence == "2025-S1") %>%  
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = T, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", otto = 0.5,missing = F)

print(session_trans_2025_court$plots$seq)
print(session_trans_2025_court$plots$rt_count)
print(session_trans_2025_court$plots$sil)
plot(as.dendrogram(session_trans_2025_court$plots$dendo), leaflab="none")
plot(sort(session_trans_2025_court$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  session_trans_2025_court$seq_obj,
  group = session_trans_2025_court$clusters$cluster,
  # sortv = session_trans_2025$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)



### jour HAM ----
# 10 clusters
jour_ham_2018 <- Hippo_2018 |> filter(semestre_incidence == "2018-S1" ) |>  
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = T, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
  make_sequence_matrix(granularity = "day", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 10, seq_distance = "HAM")



# 10 clusters
jour_ham_2025 <- Hippo_2025 |> filter(semestre_incidence == "2025-S1") |>  
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = T, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT",  cval = 2, nb_cluster = 10, seq_distance = "HAM")



##### HAM----
# 9 clusters
WEEK_ham_2018_court <- Hippo_2018 |> 
  filter(semestre_incidence == "2018-S1") |>  
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |>  
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 9, seq_distance = "HAM")

print(WEEK_ham_2018_court$plots$seq)
print(WEEK_ham_2018_court$plots$rt_count)
print(WEEK_ham_2018_court$plots$sil)
plot(as.dendrogram(WEEK_ham_2018_court$plots$dendo), leaflab="none")
plot(sort(WEEK_ham_2018_court$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  WEEK_ham_2018_court$seq_obj,
  group = WEEK_ham_2018_court$clusters$cluster,
  # sortv = WEEK_ham_2018_court$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)


# 8 clusters
week_ham_2025_court <- Hippo_2025 |> 
  filter(semestre_incidence == "2025-S1") |>  
    prep_hippocampe(label_clean = dp_mot, t0_type = "auto", keep_breast_cancer_only = T, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = c("Autre"), chimio_adju_RT = T) |> 
  
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 8, seq_distance = "HAM")

print(week_ham_2025_court$plots$seq)
print(week_ham_2025_court$plots$rt_count)
print(week_ham_2025_court$plots$sil)
plot(as.dendrogram(week_ham_2025_court$plots$dendo), leaflab="none")
plot(sort(week_ham_2025_court$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  week_ham_2025_court$seq_obj,
  group = week_ham_2025_court$clusters$cluster,
  # sortv = WEEK_ham_2018_court$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)

## SCENARIO plus d'états----
### SCENARIO trans : ----

#### 2018 ---- 
# 9 clusters
session_trans_2018 <- Hippo_2018 |> filter(semestre_incidence == "2018-S1" ) %>%  
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 10, seq_distance ="OMstran", otto = 0.5)




#### 2025 ----
# 7 clusters
session_trans_2025 <- Hippo_2025 |> filter(semestre_incidence == "2025-S1") %>% 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", otto = 0.5,missing = F)



### jour HAM ----
# 10 clusters
jour_ham_2018 <- Hippo_2018 |> 
  filter(semestre_incidence == "2018-S1" ) |> 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "day", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 10, seq_distance = "HAM")



# 10 clusters
jour_ham_2025 <- Hippo_2025 |> 
  filter(semestre_incidence == "2025-S1") |> 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT",  cval = 2, nb_cluster = 10, seq_distance = "HAM")



##### HAM----
# 8 clusters
WEEK_ham_2018 <- Hippo_2018 |> 
  filter(semestre_incidence == "2018-S1") |> 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |>  
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 9, seq_distance = "HAM")


# 8 clusters
week_ham_2025 <- Hippo_2025 |> 
  filter(semestre_incidence == "2025-S1") |> 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 6, seq_distance = "HAM")









## STRAN ----

### SCENARIO trans : ----

#### 2018 ----
# 9 clusters pour full 
# 8 clusters
session_trans_2018_mois <- Hippo_2018 |> filter( mois_incidence == "2018-2") %>% 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", otto = 0.5)

print(session_trans_2018_mois$plots$seq)
print(session_trans_2018_mois$plots$rt_count)
plot(as.dendrogram(session_trans_2018_mois$plots$dendo), leaflab="none")
plot(sort(session_trans_2018_mois$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


### enregistrement seqplot ###
seq_save(
  c("#4DAF4A","#E41A1C", "#984EA3","#47bec7" , "#377EB8", "#f0e555"),
  "rapport_evo_schema/graph/seq/seance/18_seqii.png",
  session_trans_2018,
  "séance",
  "2018-S1",
  "I",
  "auto",
  20,10,
  2.2
)
ggsave("rapport_evo_schema/graph/seq/seance/18_rt_count.png", plot = session_trans_2018$plots$rt_count, width = 7.5, height = 6, dpi = 300)


ggseqdplot(
  session_trans_2018_mois$seq_obj,
  group = session_trans_2018_mois$clusters$cluster,
  # sortv = session_trans_2018$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)



#### 2025 ----
# 7 clusters court
# 7 clusters long
session_trans_2025_mois <- Hippo_2025 |> filter( mois_incidence == "2025-2") %>% 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
      make_sequence_matrix(granularity = "session", max_time = 60, state_absence = FALSE) |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 7, seq_distance ="OMstran", otto = 0.5,missing = F)

print(session_trans_2025_mois$plots$seq)
print(session_trans_2025_mois$plots$rt_count)
print(session_trans_2025_mois$plots$sil)
plot(as.dendrogram(session_trans_2025_mois$plots$dendo), leaflab="none")
plot(sort(session_trans_2025_mois$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  session_trans_2025_mois$seq_obj,
  group = session_trans_2025_mois$clusters$cluster,
  # sortv = session_trans_2025$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A","#E41A1C", "#984EA3","#47bec7" ,"#377EB8", "#f5ea50"),
  "rapport_evo_schema/graph/seq/test/25_seqii.png",
  session_trans_2025,
  "séance",
  "2025-S1",
  "I",
  "auto",
  20,10,
  1.9
)
ggsave("rapport_evo_schema/graph/seq/seance/25_rt_count.png", plot = session_trans_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)


### jour trans : ----


#### 2018 ----
jour_trans_2018 <- Hippo_2018 |> filter( mois_incidence == "2018-2" & NB_RT_Ksein <40) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", missing = F, step = 2,  otto = 0.5)

print(jour_trans_2018$plots$seq)
print(jour_trans_2018$plots$rt_count)
plot(as.dendrogram(jour_trans_2018$plots$dendo), leaflab="none")
plot(sort(jour_trans_2018$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/jour/trans_18_seqii.png",
  jour_trans_2018,
  "jour",
  "2018-S1",
  "I",
  "bottomright",
  50, 33
)
ggsave("rapport_evo_schema/graph/seq/jour/trans_18_rt_count.png", plot = jour_trans_2018$plots$rt_count, width = 7.5, height = 6, dpi = 300)



#### 2025 ----
jour_trans_2025 <- Hippo_2025 |> filter( mois_incidence == "2025-2" & NB_RT_Ksein <40) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 7, seq_distance ="OMstran", missing = F, step = 2, otto = 0.5)

print(jour_trans_2025$plots$seq)
print(jour_trans_2025$plots$rt_count)
print(jour_trans_2025$plots$sil)
plot(as.dendrogram(jour_trans_2025$plots$dendo), leaflab="none")
plot(sort(jour_trans_2025$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/jour/trans_25_seqi.png",
  jour_trans_2025,
  "jour",
  "2025-S1",
  "i",
  "bottomright",
  50, 33
)
ggsave("rapport_evo_schema/graph/seq/jour/trans_25_rt_count.png", plot = jour_trans_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)



### jour HAM ----
# 10 clusters
jour_ham_2018 <- Hippo_2018 |> 
  filter(mois_incidence == "2018-2" ) |> 
  prep_hippocampe(t0_type = "auto", keep_breast_cancer_only = FALSE) |> 
  make_sequence_matrix(granularity = "day", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 10, seq_distance = "HAM")

print(jour_ham_2018$plots$seq)
print(jour_ham_2018$plots$rt_count)
plot(as.dendrogram(jour_ham_2018$plots$dendo), leaflab="none")
plot(sort(jour_ham_2018$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  jour_ham_2018$seq_obj,
  group = jour_ham_2018$clusters$cluster,
  # sortv = jour_ham_2018$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/jour/ham_18_seqii.png",
  jour_ham_2018,
  "jour",
  "2018-S1",
  "I",
  "auto",
  50, 33, 
  5
)
ggsave("rapport_evo_schema/graph/seq/jour/ham_18_rt_count.png", plot = jour_ham_2018$plots$rt_count, width = 7.5, height = 6, dpi = 300)


# 10 clusters
jour_ham_2025 <- Hippo_2025 |> 
  filter(mois_incidence == "2025-2" ) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = FALSE) |> 
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 10, seq_distance = "HAM")

print(jour_ham_2025$plots$seq)
print(jour_ham_2025$plots$rt_count)
plot(as.dendrogram(jour_ham_2025$plots$dendo), leaflab="none")
plot(sort(jour_ham_2025$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  jour_ham_2025$seq_obj,
  group = jour_ham_2025$clusters$cluster,
  # sortv = jour_ham_2025$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/jour/ham_25_seqd.png",
  jour_ham_2025,
  "jour",
  "2025-S1",
  "d",
  "auto",
  50, 33,
  5
)
ggsave("rapport_evo_schema/graph/seq/jour/ham_25_rt_count.png", plot = jour_ham_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)


### WEEK trans :  ----

#### 2018 ----

week_trans_2018 <- Hippo_2018 |> filter( mois_incidence == "2018-2" & NB_RT_Ksein <40) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 700, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", missing = F, step = 1, otto = 0.5)

print(week_trans_2018$plots$seq)
print(week_trans_2018$plots$rt_count)
plot(as.dendrogram(week_trans_2018$plots$dendo), leaflab="none")
plot(sort(week_trans_2018$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/week/trans_18_seqii.png",
  week_trans_2018,
  "semaine",
  "2018-S1",
  "I",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/trans_18_rt_count.png", plot = week_trans_2018$plots$rt_count, width = 7.5, height = 6, dpi = 300)


#### 2025 ----
week_trans_2025 <- Hippo_2025 |> filter( mois_incidence == "2025-2") |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 700, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 4, seq_distance ="OMstran", missing = F, step = 1, otto = 0.5)

print(week_trans_2025$plots$seq)
print(week_trans_2025$plots$rt_count)
plot(as.dendrogram(week_trans_2025$plots$dendo), leaflab="none")
plot(sort(week_trans_2025$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/week/trans_25_seqii.png",
  week_trans_2025,
  "semaine",
  "2025-S1",
  "I",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/trans_25_rt_count.png", plot = week_trans_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)



##### HAM----
# 9 clusters court
WEEK_ham_2018_mois <- Hippo_2018 |> 
  filter(mois_incidence == "2018-2" & NB_RT_Ksein < 40) |> 
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 9, seq_distance = "HAM")

print(WEEK_ham_2018_mois$plots$seq)
print(WEEK_ham_2018_mois$plots$rt_count)
plot(as.dendrogram(WEEK_ham_2018_mois$plots$dendo), leaflab="none")
plot(sort(WEEK_ham_2018_mois$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  WEEK_ham_2018_mois$seq_obj,
  group = WEEK_ham_2018_mois$clusters$cluster,
  # sortv = WEEK_ham_2018$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) + scale_color_manual(values = couleurs_etats)

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/week/ham_18_seqd.png",
  WEEK_ham_2018,
  "semaine",
  "2018-S1",
  "d",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/ham_18_rt_count.png", plot = WEEK_ham_2018$plots$rt_count, width = 7.5, height = 6, dpi = 300)


# 10 clusters courts
# 6 clusters longs
week_ham_2025_mois <- Hippo_2025 |> 
  filter(mois_incidence == "2025-2" ) |>  
    prep_hippocampe(label_clean = dp_mot_long, t0_type = "auto", keep_breast_cancer_only = F, 
      filter_dp = c("Z5101","Z5100", "Z511"), filter_out = NULL, chimio_adju_RT = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 365, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", cval = 2, nb_cluster = 6, seq_distance = "HAM")

print(week_ham_2025_mois$plots$seq)
print(week_ham_2025_mois$plots$rt_count)
plot(as.dendrogram(week_ham_2025_mois$plots$dendo), leaflab="none")
plot(sort(week_ham_2025_mois$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

ggseqdplot(
  week_ham_2025_mois$seq_obj,
  group = week_ham_2025_mois$clusters$cluster,
  # sortv = WEEK_ham_2018$mds#,
  # main = paste0("Trajectoires individuelles par cluster (",intervalle,")"),
  # xlab = paste0("Position dans la séquence (",granularite,")"),
  # ylab = "Séquences individuelles",
  # with.legend = position_legend,
  # cex.legend = taille_legend
) 

+ scale_color_manual(values = couleurs_etats)

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3","#f0e555", "#377EB8", "#f0a855","#47bec7"),
  "rapport_evo_schema/graph/seq/test/ham_25_seqii.png",
  week_ham_2025,
  "semaine",
  "2025-S1",
  "I",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/ham_25_rt_count.png", plot = week_ham_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)


### CHI2----
week_CHI2_2025 <- Hippo_2025 |> 
  filter(mois_incidence == "2018-2" & NB_RT_Ksein < 40) |>
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = FALSE) |> 
  make_sequence_matrix(granularity = "week", max_time = 700, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", nb_cluster = 10, seq_distance ="CHI2", missing = F, step = 5)

print(week_CHI2_2025$plots$seq)
print(week_CHI2_2025$plots$rt_count)
plot(as.dendrogram(week_CHI2_2025$plots$dendo), leaflab="none")
plot(sort(week_CHI2_2025$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3","#47bec7", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/week/chi2_25_seqii.png",
  week_CHI2_2025,
  "semaine",
  "2025-S1",
  "I",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/chi2_25_rt_count.png", plot = week_CHI2_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)


### EUCLID----
week_EUCL_2025 <- Hippo_2025 |> 
  filter(mois_incidence == "2025-2" & NB_RT_Ksein < 40) |>
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = FALSE) |> 
  make_sequence_matrix(granularity = "week", max_time = 700, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", nb_cluster = 12, seq_distance ="CHI2", missing = T, step = 1)

print(week_EUCL_2025$plots$seq)
print(week_EUCL_2025$plots$rt_count)
plot(as.dendrogram(week_EUCL_2025$plots$dendo), leaflab="none")
plot(sort(week_EUCL_2025$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")

### enregistrement seqplot ###
seq_save(
  c("#4DAF4A", "#E41A1C", "#984EA3", "#377EB8", "#f0a855","#f0e555"),
  "rapport_evo_schema/graph/seq/week/euclid_25_seqii.png",
  week_EUCL_2025,
  "semaine",
  "2025-S1",
  "I",
  "auto",
  20, 14,
  2
)
ggsave("rapport_evo_schema/graph/seq/week/chi2_25_rt_count.png", plot = week_EUCL_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)



  
# filtre du délai entre la chir et la 1ere rt



# différentes seq_dist "OM", "OMloc", "OMslen", "OMspell", "OMstran", "HAM", "DHD", "CHI2", "EUCLID", "LCS", "LCP", "RLCP", "NMS", "NMSMST", "SVRspell", or "TWED"
# filtre = c("Z5100", "Z5101", "C500", "C501", "C502", "C503", "C504", "C505", "C506", "C507", "C508", "C509")


  
## Différents Scenarii ----

# source("functions_AS_analysis.R")

### Par jour ----

# jour OM --> duration
jour_OM <- Hippocampe |> 
  prep_hippocampe(t0_type = "prep") |> 
  make_sequence_matrix(granularity = "day", max_time = 70, state_absence = "repos") |> 
  run_sequence_analysis(cost_method = "CONSTANT", nb_cluster = 5, seq_distance = "OM", missing = T)

print(jour_OM$plots$rt_count)
print(jour_OM$plots$sil)
plot(as.dendrogram(jour_OM$plots$dendo), leaflab="none")





# jour CHI2 : Analyse avec CHI2 en prenant en compte la temporalité avec step
jour_CHI2 <- Hippocampe |> 
  prep_hippocampe(t0_type = "1st_rt", keep_breast_cancer_only = T) |> 
  make_sequence_matrix(granularity = "day", max_time = 60, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 5, seq_distance ="CHI2", missing = T, step = 40)


print(jour_CHI2$plots$rt_count)
print(jour_CHI2$plots$sil)
plot(as.dendrogram(jour_CHI2$plots$dendo), leaflab="none")


# jour trans : 

jour_trans <- Hippo_2018 |> filter( mois_incidence == "2018-7" & NB_RT_Ksein <40) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "day", max_time = 400, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 7, seq_distance ="OMstran", missing = F, step = 5)

print(jour_trans$plots$rt_count)
print(jour_trans$plots$sil)
plot(as.dendrogram(jour_trans$plots$dendo), leaflab="none")
plot(sort(jour_trans$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


### Par semaine ----

# WEEK SEMAINE : 
week_OM <- Hippocampe |> 
  prep_hippocampe(t0_type = "1st_rt", keep_breast_cancer_only = T, filter_motifs = NULL) |> 
  make_sequence_matrix(granularity = "week", max_time = 60, state_absence = 0) |> 
  run_sequence_analysis(
    cost_method = "CONSTANT", nb_cluster = 6, seq_distance = "OM", missing = TRUE)

print(week_OM$plots$rt_count)
print(week_OM$plots$sil)


# WEEK CHI2 : Analyse avec CHI2 en prenant en compte la temporalité avec step
week_CHI2 <- Hippocampe |> 
  prep_hippocampe(t0_type = "1st_rt", keep_breast_cancer_only = T) |> 
  make_sequence_matrix(granularity = "week", max_time = 200, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 6, seq_distance ="CHI2", missing = T, step = 5)


print(week_CHI2$plots$rt_count)
print(week_CHI2$plots$sil)
plot(sort(week_CHI2$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


# WEEK trans : 
week_trans <- Hippo_2025 |> filter( mois_incidence == "2025-2" & NB_RT_Ksein <40) |> 
  prep_hippocampe(t0_type = "chirurgie", keep_breast_cancer_only = F) |> 
  make_sequence_matrix(granularity = "week", max_time = 400, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 9, seq_distance ="OMstran", missing = F, step = 5)

print(week_trans$plots$rt_count)
print(week_trans$plots$sil)
plot(as.dendrogram(week_trans$plots$dendo), leaflab="none")
plot(sort(week_trans$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")




# source("functions_AS_analysis.R")

### Par Séance ----
# SCENARIO SESSION OM : classique en prenant en compte seulement les séances sans info suplémentaires que les RT en cancers du sein
SESSION_OM <- Hippocampe |> filter(annee_incidence ==2024) %>% 
  prep_hippocampe(t0_type = "1st_rt", keep_breast_cancer_only = T,filter_dp = c("Z5101","Z5100")) |> 
  make_sequence_matrix(granularity = "session", max_time = 200, state_absence = "repos") |> 
  run_sequence_analysis(
    cost_method = "CONSTANT", nb_cluster = 5 , seq_distance = "OM", missing = T)

print(SESSION_OM$plots$rt_count)
print(SESSION_OM$plots$sil)
plot(as.dendrogram(SESSION_OM$plots$dendo), leaflab="none")
plot(sort(SESSION_OM$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")





# SCÉNARIO CHI2 : Analyse avec CHI2 en prenant en compte la temporalité avec step
session_CHI2 <- Hippocampe |> 
  prep_hippocampe(t0_type = "prep", keep_breast_cancer_only = T) |> 
  make_sequence_matrix(granularity = "session", max_time = 60, state_absence = 'repos') |> 
  run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 7, seq_distance ="CHI2", missing = T, step = 25)


print(session_CHI2$plots$rt_count)
print(session_CHI2$plots$sil)

# SCENARIO trans : 

session_trans <- Hippo_2025 |> filter( mois_incidence == "2025-2" & NB_RT_Ksein <40) %>% 
    prep_hippocampe(t0_type = "incidence", keep_breast_cancer_only = F, filter_dp = c("Z5101","Z5100", "Z511")) |> 
      make_sequence_matrix(granularity = "session", max_time = 600, state_absence = 'repos') |> 
        run_sequence_analysis(cost_method = "CONSTANT", indel = 1, nb_cluster = 8, seq_distance ="OMstran")


print(session_trans$plots$rt_count)
print(session_trans$plots$sil)
plot(as.dendrogram(session_trans$plots$dendo), leaflab="none")
plot(sort(session_trans$plots$dendo$height, decreasing=TRUE)[1:15], type="s", xlab="nb de classes", ylab="inertie")


ggsave("graph/barplot_stran_PACA.png", plot = session_trans$plots$rt_count, width = 7.5, height = 6, dpi = 300)
