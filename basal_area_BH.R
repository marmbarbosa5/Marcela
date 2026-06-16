library(readxl)
basal_BH <- read_excel("diversidade/BH/flora_BH.xlsx")
View(basal_BH)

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
basal_BH %>% 
  group_by(tecnica) %>% 
  summarise(Shapiro_p = shapiro.test(area_basal)$p.value)

shapiro.test(basal_BH$area_basal[basal_BH$tecnica == "MRN"])
shapiro.test(basal_BH$area_basal[basal_BH$tecnica == "BRN"])

BH_wilcox_basal<-wilcox.test(area_basal ~ tecnica, 
                             data = basal_BH, 
                             exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(BH_wilcox_basal)

basal_BH %>% group_by(tecnica) %>% summarise(mediana = median(area_basal), IQR = IQR, na.rm=T)

rstatix::wilcox_effsize(basal_BH, area_basal ~ tecnica)
