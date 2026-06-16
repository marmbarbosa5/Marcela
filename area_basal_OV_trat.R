rm(list = ls())
library(readxl)

basal_OV <- read_excel("./proc/flora_OV.xlsx")
#View(basal_OV)

unique(basal_OV$tecnica)

basal_OV<-basal_OV %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNY_100" = "BRN",
      "BRNY_C" = "BRN",
      "BRNY_CCR" = "BRN",
      "MRNdro" = "MRN",
      "MRNmecIN" = "MRN",
      "MRNdroCR" = "MRN"
    )
  )

resumo_basal <- basal_OV  %>%
  group_by(tecnica, DAP_classe) %>%
  summarize(
    media_area_basal = mean(area_basal, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(resumo_basal, "./outputs/OV_resumo_basal.csv", row.names = FALSE)