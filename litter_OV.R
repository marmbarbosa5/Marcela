library(readxl)
litter_results <- read_excel("diversidade/OV_BH/litter_results.xlsx", 
                             sheet = "plot_litter_results")

litter_results$projectName=="OV"

dados_split <- split(litter_results, litter_results$projectName)
OV_litter <- dados_split$OV
BH_litter<-dados_split$BH

View(OV_litter)
unique(OV_litter$restorationTechnique)
OV_litter <- OV_litter %>%
  rename(
    tecnica = restorationTechnique,
    fazenda = projectName,
    serrapilheira = dryWeightKG
  )

OV_litter<-OV_litter %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNYCR" = "BRN",
      "BRNC" = "BRN",
      "BRNY_100_2" = "BRN",
      "BRNY_100_1" = "BRN",
      "MRND" = "MRN"
    )
  )

View(OV_litter)

shapiro.test(OV_litter$serrapilheira[OV_litter$tecnica == "MRN"])
shapiro.test(OV_litter$serrapilheira[OV_litter$tecnica == "BRN"])

OV_wilcox_litter<-wilcox.test(serrapilheira ~ tecnica, 
                             data = OV_litter, 
                             exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(OV_wilcox_litter)

OV_litter %>% group_by(tecnica) %>% summarise(mediana = median(serrapilheira), IQR = IQR, na.rm=T)

rstatix::wilcox_effsize(OV_litter, serrapilheira ~ tecnica)
