rm(list = ls())
library(readxl)
library(dplyr)

biomass_BH <- read_excel("./proc/tree-related_results.xlsx", 
                                   sheet = "class_data_AGB")
#View(biomass_BH)
unique(biomass_BH$restorationTechnique)

biomass_BH<-biomass_BH %>%
  mutate(
    restorationTechnique = recode(
      restorationTechnique,
      "BRNYCR" = "BRN",
      "BRNC" = "BRN",
      "BRNC_CG"  = "BRN",
      "BRNC_SG"="BRN",
      "BRNYCR" = "BRN" ,
      "BRNY_100_1"= "BRN",
      "BRNY_100_2" = "BRN",
      "BRNY_100_CG" = "BRN",
      "BRNY_100_SG" = "BRN",
      "MRNYC" = "MRN",
      "MRND" = "MRN" ,
      "MRND_mudas" = "MRN",
      "MRND_sem_intervencao" ="MRN",
      "MRND_sementes" = "MRN"
    )
  )


biomass_BH <- biomass_BH %>%
  group_by(restorationTechnique,sizeClass) %>%
  summarize(
    media_AGB_Mg_ha = mean(AGB_Mg_ha, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(biomass_BH, "./outputs/BH_biomassa.csv", row.names = FALSE)
