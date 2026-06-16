rm(list=ls())

if (!("readxl" %in% installed.packages())) install.packages("readxl")
if (!("readr" %in% installed.packages())) install.packages("readxl")


# Riqueza e abundância ---------------------------------------------------------

# Área restaurada
use_rest = T
source("./scripts/main_ER.R")

# Vegetação nativa
use_rest = F
source("./scripts/main_ER.R")


# Diversidade ------------------------------------------------------------------
source("./scripts/ER_fisher_veg_nativa.R")
source("./scripts/ER_fisher_trat_DAP_maior_10.R")
source("./scripts/ER_fisher_trat_DAP_menor_10.R")


# Biomassa ---------------------------------------------------------------------
source("./scripts/biomassa_ER_trat.R")


# Área basal -------------------------------------------------------------------
source("./scripts/area_basal_ER_trat.R")


# Serrapilheira ----------------------------------------------------------------
source("./scripts/litter_ER_trat.R")