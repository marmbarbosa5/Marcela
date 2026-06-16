View(BH_litter)
unique(BH_litter$restorationTechnique)

BH_litter <- BH_litter %>%
  rename(
    tecnica = restorationTechnique,
    fazenda = projectName,
    serrapilheira = dryWeightKG
  )

BH_litter<-BH_litter %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNC_CG"  = "BRN",
      "BRNY_100_CG" = "BRN",
      "BRNY_100_SG" = "BRN",
      "BRNC_SG" = "BRN",
      "MRND_sementes" = "BRN",
      "MRND_mudas"  = "MRN",
      "MRNYC"  = "MRN",
      "MRND_sem_intervencao" = "MRN"
    )
  )

unique(BH_litter$tecnica)
View(BH_litter)

shapiro.test(BH_litter$serrapilheira[BH_litter$tecnica == "MRN"])
shapiro.test(BH_litter$serrapilheira[BH_litter$tecnica == "BRN"])

BH_wilcox_litter<-wilcox.test(serrapilheira ~ tecnica, 
                              data = BH_litter, 
                              exact = FALSE) # 'exact = FALSE' é recomendado para amostras maiores
print(BH_wilcox_litter)

rstatix::wilcox_effsize(BH_litter, serrapilheira ~ tecnica)
 