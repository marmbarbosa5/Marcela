rm(list = ls())
library(readxl)
library(dplyr)

biomass_OV <- read_excel("./proc/tree-related_results.xlsx", 
                         sheet = "class_data_AGB")
#View(biomass_OV)

unique(biomass_OV$restorationTechnique)

biomass_OV<-biomass_OV %>%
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

biomass_OV <- biomass_OV %>%
  filter(projectName == "OV") %>%
  group_by(restorationTechnique,sizeClass) %>%
  summarize(
    media_AGB_Mg_ha = mean(AGB_Mg_ha, na.rm = TRUE),
    n_individuos = n()
  )

write.csv(biomass_OV, "./outputs/OV_biomassa.csv", row.names = FALSE)