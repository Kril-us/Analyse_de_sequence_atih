
# Extraction  ATTENTION, à ne faire qu'une fois dans les serveurs de l'ATIH pour éviter de surcharger !!!
# Ou à récupérer dans le dossier Data
source("Extraction_PMSI_cancer_sein/__init__.R")

source("Extraction_PMSI_cancer_sein/fonctions.R")

source("Extraction_PMSI_cancer_sein/Extraction.R")


cat("======================================================================= \n 
Extraction PMSI FINIE
\n=======================================================================")
beep("shotgun")



# librairies et objets
source("R_files/__init__.R")

# fonctions utiles
source("R_files/functions_AS_analysis.R")

#  data management
source("R_files/data_management.R")

# Données SAE
source("R_files/anal_SAE.R")



#  checks
#source("R_files/check.R")


cat("======================================================================= \n 
FINI 
\n=======================================================================")
beep("shotgun")

# Prediction régression hiérarchique
source("R_files/prediction.R")


# graphiques

## stat desc générales
source("R_files/stat_desc_general.R")

## stat desc générales
source("R_files/stat_desc_SAE.R")

## table desc générales
source("R_files/table_desc.R")


# analyse de séquence 
## Attention peut être très longue à tourner (plusieurs jours)

source("R_files/scenario.R")