#########################     Flowchart    #####################################
liste_ident %>% count()
distinct(incidence_2018_2024,anonyme) %>% pull(anonyme) %>%  length()

distinct(rt_Ksein_ano_w_meta,anonyme) %>% pull(anonyme) %>%  length()
distinct(rt_Ksein_ano_meta,anonyme) %>% pull(anonyme) %>%  length()
distinct(chir_ano,anonyme) %>% pull(anonyme) %>%  length()
distinct(rtchir_k_sein_ano,anonyme) %>% pull(anonyme) %>%  length()
cc = rt_Ksein_ano_w_meta |>
  anti_join(rt_Ksein_ano_meta, by = "anonyme")
distinct(cc,anonyme) %>% pull(anonyme) %>%  length()

full_indicatrice_sus %>% count()
distinct(full_indicatrice_sus ,anonyme) %>% pull(anonyme) %>%  length()

# Flow chart chir proxy
distinct(meta_ano ,anonyme) %>% pull(anonyme) %>%  length()
distinct(chir_proxy_incidence_finess ,anonyme) %>% pull(anonyme) %>%  length()


################################################################################


