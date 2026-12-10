


# librairies et objets
source("R_files/__init__.R")

# fonctions utiles
source("R_files/functions_AS_analysis.R")

#  data management
source("R_files/data_management.R")

# Données SAE
source("R_files/anal_SAE.R")

# Prediction régression hiérarchique
source("R_files/prediction.R")


#  checks
#source("R_files/check.R")


cat("======================================================================= \n 
FINI 
\n=======================================================================")
beep("shotgun")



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