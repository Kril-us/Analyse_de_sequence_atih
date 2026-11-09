
# vérification que chaque patiente garde son opération de chir d'éxérèse

#dim(Hippocampe %>% summarise(.by = anonyme, moyenne_chir_par_patiente = sum(nb_actes_chir)) %>% filter(moyenne_chir_par_patiente >= 1))[1] == n_distinct(Hippocampe$anonyme)
