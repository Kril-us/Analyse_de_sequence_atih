mes_couleurs = c(
  "repos" = "#f0a855",
  "Autre" ="#4DAF4A",
  "Chimio" = "#E41A1C",
  "Chirurgie" = "#984EA3", 
  "Radiothérapie" = "#377EB8", 
  "Séance de préparation à la RT" = "#f0e555",
  "Immunothérapie" = "#1101019c"
)

# Dossier de destination
out_dir <- "rapport_evo_schema/graph/seq"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- 1. ggseqiplot (Index plot) ---
p_seqi <- ggseqiplot(
  session_trans_2018_court$seq_obj,
  group = session_trans_2018_court$clusters$cluster
) +
  scale_fill_manual(values = mes_couleurs) +
  scale_color_manual(values = mes_couleurs) + # utile si border = TRUE
  theme_minimal()

ggsave(
  filename = file.path(out_dir, "ggseqiplot_2018.png"),
  plot = p_seqi,
  width = 10, height = 7, dpi = 300, bg = "white"
)

# --- 2. ggseqdplot (Distribution plot) ---
p_seqd <- ggseqdplot(
  session_trans_2018_court$seq_obj,
  group = session_trans_2018_court$clusters$cluster
) +
  scale_fill_manual(values = mes_couleurs) +
  theme_minimal()

ggsave(
  filename = file.path(out_dir, "ggseqdplot_2018.png"),
  plot = p_seqd,
  width = 10, height = 7, dpi = 300, bg = "white"
)

# --- 3. Silhouette plot ---
# Si $plots$sil est un objet ggplot (ex: factoextra::fviz_silhouette) :
ggsave(
  filename = file.path(out_dir, "silhouette_2018.png"),
  plot = session_trans_2018_court$plots$sil,
  width = 8, height = 6, dpi = 300, bg = "white"
)

# --- 4. Graphique d'inertie du dendrogramme (R base) ---
png(
  filename = file.path(out_dir, "inertie_dendro_2018.png"),
  width = 2400, height = 1800, res = 300
)
plot(
  sort(session_trans_2018_court$plots$dendo$height, decreasing = TRUE)[1:15],
  type = "s",
  xlab = "nb de classes",
  ylab = "inertie",
  main = "Inertie du dendrogramme (2018-S1)"
)
dev.off()

# --- (Bonus) Dendrogramme (R base) ---
png(
  filename = file.path(out_dir, "dendrogramme_2018.png"),
  width = 2400, height = 1800, res = 300
)
plot(as.dendrogram(session_trans_2018_court$plots$dendo), leaflab = "none")
dev.off()