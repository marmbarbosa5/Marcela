rm(list = ls())
library(readxl)

basal_BH <- read_excel("./proc/flora_BH.xlsx")
#View(basal_BH)

unique(basal_BH$tecnica)

basal_BH<-basal_BH %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNY_100" = "BRN",
      "BRNYC" = "BRN",
      "MRNdro_sementes" = "MRN",
      "MRNdro_mudas"= "MRN",
      "MRNmecIN" = "MRN",
      "MRNdro_sem_intervencao" = "MRN"
    )
  )

resumo_basal <- basal_BH  %>%
  group_by(tecnica, DAP_classe) %>%
  summarize(
    media_area_basal = mean(area_basal, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(resumo_basal, "./outputs/BH_resumo_basal.csv", row.names = FALSE)