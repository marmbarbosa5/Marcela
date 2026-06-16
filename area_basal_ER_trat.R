rm(list = ls())
library(readxl)
library(dplyr)

flora_ER_full <- read_excel("./proc/flora_ER_full.xlsx")
#View(flora_ER_full)

resumo_basal <- flora_ER_full %>%
  group_by(tecnica, DAP_classe) %>%
  summarize(
    media_area_basal = mean(area_basal, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(resumo_basal, "./outputs/ER_resumo_basal.csv", row.names = FALSE)
