rm(list=ls())

if (!("readxl" %in% installed.packages())) install.packages("readxl")
if (!("readr" %in% installed.packages())) install.packages("readxl")

use_BH = T

# Riqueza e abundância ---------------------------------------------------------

# Área restaurada
use_rest = T
source("./scripts/main_BH_OV.R")

# Vegetação nativa
use_rest = F
source("./scripts/main_BH_OV.R")


# Diversidade ------------------------------------------------------------------
source("./scripts/divers_BH_nativa.R")
source("./scripts/divers_BH_rest.R")
source("./scripts/BH_fisher_trat.R")


# Biomassa ---------------------------------------------------------------------
source("./scripts/biomassa_BH_trat.R")


# Área basal -------------------------------------------------------------------
source("./scripts/area_basal_BH_trat.R")


# Serrapilheira ----------------------------------------------------------------
source("./scripts/litter_BH_trat.R")
