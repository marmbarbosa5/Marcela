rm(list = ls())
library(readxl)
library(dplyr)

biomass_ER <- read_excel("diversidade/ER/biomassa/tree-related_results_2.xlsx", 
                                     sheet = "class_data_AGB")
View(biomass_ER)

biomass_ER<-biomass_ER %>%
  mutate(
    restorationTechnique = recode(
      restorationTechnique,
      "ARN_1" = "ARN",
      "ARN_2" = "ARN",
      "BRNYCR_SG" = "BRN",
      "BRNYC_CG" = "BRN",
      "BRNY_100_CG" = "BRN",
      "MRND" = "MRN",
      "MRND_1" = "MRN",
      "MRND_2" ="MRN",
      "MRNDR" = "MRN",
      "BRNYC_SG" = "BRN"
    )
  )


biomass_ER <- biomass_ER %>%
  group_by(restorationTechnique,sizeClass) %>%
  summarize(
    media_AGB_Mg_ha = mean(AGB_Mg_ha, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(resumo_basal, "resumo_basal.csv", row.names = FALSE)
