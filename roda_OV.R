rm(list=ls())

if (!("readxl" %in% installed.packages())) install.packages("readxl")
if (!("readr" %in% installed.packages())) install.packages("readxl")

use_BH = F

# Riqueza e abundância ---------------------------------------------------------

# Área restaurada
use_rest = T
source("./scripts/main_BH_OV.R")

# Vegetação nativa
use_rest = F
source("./scripts/main_BH_OV.R")


# Diversidade ------------------------------------------------------------------
source("./scripts/OV_fisher_trat.R")
source("./scripts/divers_OV_nativa.R")
source("./scripts/divers_OV_rest.R")


# Biomassa ---------------------------------------------------------------------
source("./scripts/biomassa_OV_trat.R")


# Área basal -------------------------------------------------------------------
source("./scripts/area_basal_OV_trat.R")


# Serrapilheira ----------------------------------------------------------------
source("./scripts/litter_OV_trat.R")
