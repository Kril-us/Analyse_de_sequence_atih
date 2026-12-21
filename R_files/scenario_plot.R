mes_couleurs = c(
  "repos" = "#f0a855",
  "Autre" ="#4DAF4A",
  "Chimiothérapie" = "#E41A1C",
  "Chirurgie" = "#984EA3", 
  "Radiothérapie" = "#377EB8", 
  "Séance de préparation à la RT" = "#f0e555",
  "Immunothérapie" = "#534848",
  "Trastuzumab" = "#77c0b6c2"
)

# Dossier de destination 

out_dir <- "rapport_evo_schema/graph/seq"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- 1. ggseqiplot (Index plot) ---
p_seqi <- ggseqiplot(
  week_ham_2025$seq_obj,
  group = week_ham_2025$clusters$cluster,
  sortv = "from.start"
) +
  scale_fill_manual(values = mes_couleurs,name = "Type de séance") +
  scale_color_manual(values = mes_couleurs,name = "Type de séance") + # utile si border = TRUE
  labs(
    y = "Séquences", # Remplace "# sequences"
    fill = "Type de séance"   # Sécurité si vous n'utilisez pas scale_fill_manual
  ) +
  theme_minimal()
p_seqi

# seance/25_seqii.png"
ggsave(
  filename = file.path(out_dir, "week/ham_25_long_seqi.png"),
  plot = p_seqi,
  width = 10, height = 7, dpi = 300, bg = "white"
)

# --- 2. ggseqdplot (Distribution plot) ---
p_seqd <- ggseqdplot(
  week_ham_2025$seq_obj,
  group = week_ham_2025$clusters$cluster
) +
  scale_fill_manual(values = mes_couleurs, name = "Type de séance") +
  labs(
    y = "Séquences", # Remplace "# sequences"
    fill = "Type de séance"   # Sécurité si vous n'utilisez pas scale_fill_manual
  ) +
  theme_minimal()
p_seqd

ggsave(
  filename = file.path(out_dir, "week/ham_25_long_seqd.png"),
  plot = p_seqd,
  width = 10, height = 7, dpi = 300, bg = "white"
)


# --- 4. Graphique d'inertie du dendrogramme (R base) ---
png(
  filename = file.path(out_dir, "week/inertie_dendro_ham_25_long.png"),
  width = 2400, height = 1800, res = 300
)
plot(
  sort(week_ham_2025$plots$dendo$height, decreasing = TRUE)[1:15],
  type = "s",
  xlab = "nb de classes",
  ylab = "inertie",
  main = "Inertie du dendrogramme (2025-S1)"
)
dev.off()

# --- (Bonus) Dendrogramme (R base) ---
png(
  filename = file.path(out_dir, "week/dendro_ham_25_long.png"),
  width = 2400, height = 1800, res = 300
)
plot(as.dendrogram(week_ham_2025$plots$dendo), leaflab = "none")
dev.off()

# Rt count

ggsave("rapport_evo_schema/graph/seq/week/ham_25_long_rt_count.png", plot = week_ham_2025$plots$rt_count, width = 7.5, height = 6, dpi = 300)
