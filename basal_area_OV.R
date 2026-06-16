library(readxl)
basal_OV <- read_excel("diversidade/flora_OV.xlsx")
View(basal_OV)

unique(basal_OV$tecnica)

basal_OV<-basal_OV %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNY_100" = "BRN",
      "BRNY_CCR" = "BRN",
      "BRNY_C" = "BRN",
      "MRNdro" = "MRN",
      "MRNmecIN"= "MRN",
      "MRNdroCR" = "MRN",
      
    )
  )

basal_OV %>% 
  group_by(tecnica) %>% 
  summarise(Shapiro_p = shapiro.test(area_basal)$p.value)

shapiro.test(basal_OV$area_basal[basal_OV$tecnica == "MRN"])
shapiro.test(basal_OV$area_basal[basal_OV$tecnica == "BRN"])

OV_wilcox_basal<-wilcox.test(area_basal ~ tecnica, 
                       data = basal_OV, 
                       exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(OV_wilcox_basal)

basal_OV %>% group_by(tecnica) %>% summarise(mediana = median(area_basal), IQR = IQR(area_basal))

rstatix::wilcox_effsize(basal_OV, area_basal ~ tecnica)

