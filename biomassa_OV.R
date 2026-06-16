biomassa_OV <- read_excel("diversidade/ER/biomassa/biomassa_regreen.xlsx", 
                          sheet = "biomassa_OV")
View(biomassa_OV)
unique(biomassa_OV$tecnica)

library(dplyr)

biomassa_OV<-biomassa_OV %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNC" = "BRN",
      "BRNYCR" = "BRN",
      "BRNY_100_1" = "BRN",
      "BRNY_100_2" = "BRN",
      "MRND" = "MRN"
    )
  )

unique(biomassa_OV$tecnica)

#########################teste de normalidade########################

biomassa_OV %>% 
  group_by(tecnica) %>% 
  summarise(
    shapiro_p = shapiro.test(biomassa)$p.value
  )

model_OV <- aov(biomassa ~ tecnica, data = biomassa_OV)
shapiro.test(biomassa_OV$biomassa[biomassa_OV$tecnica == "MRN"])
shapiro.test(biomassa_OV$biomassa[biomassa_OV$tecnica == "BRN"])


OV_wilcox<-wilcox.test(biomassa ~ tecnica, 
            data = biomassa_OV, 
            exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(OV_wilcox)

biomassa_OV %>% group_by(tecnica) %>% summarise(mediana = median(biomassa), IQR = IQR(biomassa))

rstatix::wilcox_effsize(biomassa_OV, biomassa ~ tecnica)
