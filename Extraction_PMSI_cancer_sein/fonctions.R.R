
# --- Fonctions utilitaires ---
tbl_atih <- function(schema, table) {
  tbl(con, in_schema(schema, table))
}

schema_mco <- function(an) {
  paste0("prd_vue_mcobl_", as.character(an))
}

# Reconstruction des dates pour les millésimes <= 2018 (syntaxe Teradata)
ajouter_dates_si_ancien <- function(df_tbl, an) {
  if (an <= 2018) {
    df_tbl |>
      mutate(
        date_entree = sql("CAST(TRIM(annee) || '-' || LPAD(TRIM(mois), 2, '0') || '-01' AS DATE)"),
        date_sortie = sql("CAST(TRIM(annee) || '-' || LPAD(TRIM(mois), 2, '0') || '-01' AS DATE) + CAST(duree AS INTEGER)")
      )
  } else {
    df_tbl
  }
}
