rm(list = ls())
library(readxl)
library(dplyr)
biomassa_BH <- read_excel("diversidade/ER/biomassa/biomassa_regreen.xlsx", 
                               sheet = "biomassa_BH")
View(biomassa_BH)
biomassa_BH <- biomassa_BH %>%
  rename(
    tecnica = restorationTechnique,
    parcela = plotID,
    biomassa = AGB_Mg_ha
  )
unique(biomassa_BH$tecnica)
biomassa_BH<-biomassa_BH %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNC_CG" = "BRN",
      "BRNY_100_SG" = "BRN",
      "BRNC_SG" = "BRN",
      "BRNY_100_CG" = "BRN",
      "MRND_sementes" = "MRN",
      "MRND_mudas" = "MRN",
      "MRND_sem_intervencao" ="MRN",
      "MRNYC" ="MRN"
    )
)

shapiro.test(biomassa_BH$biomassa[biomassa_BH$tecnica == "MRN"])
shapiro.test(biomassa_BH$biomassa[biomassa_BH$tecnica == "BRN"])

BH_wilcox<-wilcox.test(biomassa ~ tecnica, 
                       data = biomassa_BH, 
                       exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(BH_wilcox)
biomassa_BH %>% group_by(tecnica) %>% summarise(mediana = median(biomassa), IQR = IQR(biomassa))

rstatix::wilcox_effsize(biomassa_BH, biomassa ~ tecnica)
