library(DBI)
library(odbc)
library(dplyr)
library(dbplyr)
library(purrr)
library(readr)



# --- Fenêtre temporelle ---
an = 2016:2025 # Années complètes avec les annees washout pour éviter les effets de bords
annees_washout   <- 2016:2017  # Années de contrôle des effets de bord
annees_etude     <- 2018:2025  # Années de la cohorte
annees_toutes    <- c(annees_washout, annees_etude)
annee_partielle  <- 2025       # Année incomplète (NULL si toutes complètes)
mois_max_partiel <- 6          # Strictement < 7 (1er semestre)
annee_sae        <- "2024"

# --- Chemin d'export ---
dir_export <- "Data"

# --- Référentiels de codes ---
actes_chir_all <- c(
  "QEFA0030", "QEFA0050", "QEFA0070", "QEFA0080", "QEFA0100", "QEFA0120",
  "QEFA0130", "QEFA0150", "QEFA0170", "QEFA0190", "QEFA0200", "FCFA0210",
  "FCFA0290", "FCFA0180", "QEFA0010", "QEFA0040", "QEFA0160"
)

actes_chir_exerese <- c(
  "QEFA0030", "QEFA0050", "QEFA0070", "QEFA0080", "QEFA0100", "QEFA0120",
  "QEFA0130", "QEFA0150", "QEFA0170", "QEFA0190", "QEFA0200", "QEFA0010",
  "QEFA0040", "QEFA0160"
)

actes_curage <- c(
  "QEFA0010", "QEFA0030", "QEFA0050", "QEFA0080", "QEFA0100", "QEFA0200",
  "FCFA0210", "FCFA0290", "FCFA0180"
)

actes_mastect <- c(
  "QEFA0070", "QEFA0030", "QEFA0050", "QEFA0100", "QEFA0120", "QEFA0130",
  "QEFA0150", "QEFA0190", "QEFA0200"
)

actes_tumorect <- c("QEFA0010", "QEFA0170", "QEFA0040", "QEFA0080", "QEFA0160")

atc_immuno <- c("L01XC", "L01XC17", "L01XC18", "L01XC28", "L01FF03")
atc_trastu <- c("L01XC03", "L01XC14", "L01XY02")
atc_pertu  <- c("L01XC13")
atc_beva   <- c("L01XC07")
