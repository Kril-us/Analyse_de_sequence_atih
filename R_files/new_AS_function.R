#' =====================================================================
#' Title: Modular and Reusable Sequence Analysis Pipeline using TraMineR
#' Description: An audit and refactored pipeline for sequence analysis.
#' Author: Senior R Sequence Analysis Programmer
#' Date: 2026-11-04
#' =====================================================================

# 1. SETUP & PACKAGE LOADING
# Ensure all required packages are installed and loaded
suppressPackageStartupMessages({
  library(TraMineR)
  library(tidyverse)
})

#' =====================================================================
#' MODULE 1: DATA PREPARATION & SEQUENCE OBJECT CREATION
#' =====================================================================

#' Prepare sequence object from raw data
#' 
#' @param data A data.frame containing the sequence data.
#' @param seq_cols Character vector or numeric indices of columns representing the sequence.
#' @param labels Optional character vector of long state labels.
#' @param states Optional character vector of short state codes.
#' @param cval Optional character vector or single string specifying missing value codes.
#' @return A `stslist` sequence object.
prepare_sequences <- function(data, seq_cols, labels = NULL, states = NULL, cval = NA) {
  message("-> Creating sequence object...")
  
  # Extract sequence columns
  seq_data <- data %>% select(all_of(seq_cols))
  
  # Auto-detect state alphabet if not provided
  if (is.null(states)) {
    states <- seqstatf(seq_data)$alphabet
  }
  
  # Auto-detect labels if not provided
  if (is.null(labels)) {
    labels <- states
  }
  
  # Create the stslist object
  seq_obj <- seqdef(
    seq_data,
    states = states,
    labels = labels,
    cval = cval,
    verbose = FALSE
  )
  
  message("-> Sequence object successfully created with ", nrow(seq_obj), " sequences and ", ncol(seq_obj), " time points.")
  return(seq_obj)
}


#' =====================================================================
#' MODULE 2: DISTANCE MATRIX COMPUTATION (ALL METRICS)
#' =====================================================================

#' Compute pairwise sequence distances using any TraMineR metric
#' 
#' @param seq_obj A `stslist` object.
#' @param method Character string specifying the distance metric: 
#'        "OM" (Optimal Matching), "HAM" (Hamming), "LCS" (Longest Common Subsequence),
#'        "DHD" (Dynamic Hamming Distance), "CHI2", "EUCLID", "TWED", "OMspell", etc.
#' @param sm Substitution cost matrix (required for OM, DHD, etc.). If NULL and method needs it, auto-generated.
#' @param indel Indel cost (scalar, vector, or "CONSTANT"). Default is 1.
#' @param ... Additional arguments passed to `seqdist()`.
#' @return A dist object containing pairwise distances.
compute_distances <- function(seq_obj, method = "OM", sm = "CONSTANT", indel = 1, ...) {
  message(sprintf("-> Computing distance matrix using method: %s...", method))
  
  # Handle substitution cost matrix generation if requested or needed
  if (method %in% c("OM", "DHD", "OMspell") && is.character(sm)) {
    if (sm == "CONSTANT") {
      # Default constant cost matrix (all substitutions cost 2, indel is 1)
      sm <- seqsubm(seq_obj, method = "CONSTANT", cval = 2)
    } else if (sm == "TRATE") {
      # Transition rate-based cost matrix
      sm <- seqsubm(seq_obj, method = "TRATE")
    }
  }
  
  # Compute distances based on method requirements
  if (method %in% c("OM", "DHD", "OMspell")) {
    dist_matrix <- seqdist(seq_obj, method = method, sm = sm, indel = indel, ...)
  } else {
    # Methods like HAM, LCS, EUCLID, CHI2, TWED, etc.
    dist_matrix <- seqdist(seq_obj, method = method, ...)
  }
  
  message("-> Distance matrix computation complete.")
  return(dist_matrix)
}


#' =====================================================================
#' MODULE 3: CLUSTERING & TYPOLOGY GENERATION (Optional)
#' =====================================================================

#' Perform hierarchical clustering on the distance matrix
#' 
#' @param dist_matrix A `dist` object or distance matrix.
#' @param k Number of clusters to extract.
#' @param method Agglomeration method for hclust (default "ward.D2").
#' @return A factor vector of cluster memberships.
cluster_sequences <- function(dist_matrix, k = 3, method = "ward.D2") {
  message(sprintf("-> Performing hierarchical clustering (k = %d, method = %s)...", k, method))
  cluster_tree <- hclust(as.dist(dist_matrix), method = method)
  clusters <- cutree(cluster_tree, k = k)
  return(as.factor(clusters))
}


#' =====================================================================
#' MODULE 4: FLEXIBLE PLOTTING & EXPORT ENGINE
#' =====================================================================

#' Generate and export TraMineR plots with custom palettes
#' 
#' @param seq_obj A `stslist` object.
#' @param plot_type Character string specifying plot type: 
#'        "seqi" (Index plot), "seqf" (Frequenced plot), "seqd" (State distribution),
#'        "seqms" (Mean time), "seqmt" (Modal state).
#' @param group Optional grouping factor (e.g., clusters or covariate).
#' @param palette Optional custom vector of colors for the states.
#' @param output_dir Directory where plots will be saved.
#' @param filename_prefix Prefix for the saved files.
#' @param width Plot width in inches.
#' @param height Plot height in inches.
#' @param ... Additional arguments passed to plotting functions.
generate_seq_plots <- function(seq_obj, 
                               plot_types = c("seqi", "seqf", "seqd", "seqms"), 
                               group = NULL, 
                               palette = NULL, 
                               output_dir = "./output_plots", 
                               filename_prefix = "seq_analysis",
                               width = 10, 
                               height = 8,
                               ...) {
  
  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    message(sprintf("-> Created output directory: %s", output_dir))
  }
  
  # Set custom palette if provided
  if (!is.null(palette)) {
    attr(seq_obj, "cpal") <- palette
  }
  
  for (ptype in plot_types) {
    file_path <- file.path(output_dir, paste0(filename_prefix, "_", ptype, ".png"))
    message(sprintf("-> Generating and saving %s plot to %s...", ptype, file_path))
    
    png(filename = file_path, width = width, height = height, units = "in", res = 300)
    
    switch(ptype,
           "seqi" = seqiplot(seq_obj, group = group, main = "Index Plot", ...),
           "seqf" = seqfplot(seq_obj, group = group, main = "Most Frequent Sequences", ...),
           "seqd" = seqdplot(seq_obj, group = group, main = "State Distribution Plot", ...),
           "seqms" = seqmsplot(seq_obj, group = group, main = "Mean Time Spent in States", ...),
           "seqmt" = seqmtplot(seq_obj, group = group, main = "Modal State Trajectory", ...),
           "seqr" = seqrplot(seq_obj, group = group, main = "Representative Sequences", ...),
           warning(sprintf("Unknown plot type: %s", ptype))
    )
    
    dev.off()
  }
  
  message("-> All requested plots have been successfully generated and exported.")
}


#' =====================================================================
#' EXAMPLE USAGE PIPELINE (How to run the script)
#' =====================================================================
# 
# 1. Load sample data from TraMineR
# data(mvad)

# # 2. Define sequence columns (e.g., columns 15 to 86 in mvad dataset)
# seq_columns <- 15:86

# # 3. Prepare sequence object with custom labels/states if desired
# my_seqs <- prepare_sequences(
#   data = mvad,
#   seq_cols = seq_columns,
#   states = c("emploi", "FE", "HE", "job", "school", "training", "unemp"),
#   labels = c("Employment", "Further Education", "Higher Education", "Joblessness", "School", "Training", "Unemployed")
# )

# # 4. Compute distances using different metrics (e.g., OM with TRATE costs, or HAM, or TWED)
# my_cost_matrix <- seqsubm(my_seqs, method = "TRATE")
# om_dist <- compute_distances(my_seqs, method = "OM", sm = my_cost_matrix, indel = 1)
# ham_dist <- compute_distances(my_seqs, method = "HAM")
# twed_dist <- compute_distances(my_seqs, method = "TWED", nu = 1, sm = my_cost_matrix)

# # 5. Optional: Cluster sequences based on OM distances
# my_clusters <- cluster_sequences(om_dist, k = 4)

# # 6. Generate and save custom plots with custom color palettes
# custom_colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628")
# generate_seq_plots(
#   seq_obj = my_seqs,
#   plot_types = c("seqi", "seqf", "seqd", "seqms", "seqr"),
#   group = my_clusters,
#   palette = custom_colors,
#   output_dir = "./mvad_results",
#   filename_prefix = "mvad_analysis"
# )
 