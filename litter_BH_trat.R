rm(list = ls())
library(readxl)
library(dplyr)

litter_BH <- read_excel("./proc/litter_results_ouroverde_BH.xlsx", 
                                          sheet = "BH")
#View(litter_BH)



### A coluna de interesse tem o nome muito grande. Por isso, renomeei para um nome mais curto###
names(litter_BH)[8]<-"litter_ha"

### As técnicas de restauração não estão padronizadas. Aqui é necessário agrupar com os nomes corretos###
unique(litter_BH$restorationTechnique)

litter_BH<-litter_BH %>%
  mutate(
    restorationTechnique = recode(
      restorationTechnique,
      "MRND_sementes" = "MRN",
      "MRND_mudas"  = "MRN",
      "MRND_sem_intervencao" = "MRN",
      "MRNYC" = "MRN", 
      "BRNY_100_SG" = "BRN",
      "BRNC_CG" = "BRN",
      "BRNC_SG" = "BRN",
    )
  )

##Para calcular a média de serrapilheira por tratamento###
resultado_ARN <- litter_BH %>%
  filter(restorationTechnique == "ARN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_MRN <- litter_BH %>%
  filter(restorationTechnique == "MRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_BRN <- litter_BH %>%
  filter(restorationTechnique == "BRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_BH <- litter_BH %>%
  filter(restorationTechnique %in% c("ARN","BRN","MRN")) %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

total_fazenda <- litter_BH %>%
  summarize(soma_total = sum(litter_ha, na.rm = TRUE),
            media_geral = mean(litter_ha, na.rm = TRUE))

print(total_fazenda)

## Para agrupar os resultados de cada tratamento em uma única saída###
tabela_resultados <- litter_BH %>%
  group_by(restorationTechnique) %>%
  summarize(
    media_mg_ha = mean(litter_ha, na.rm = TRUE),
    n_amostras = n()
  )

write.csv(tabela_resultados, "./outputs/BH_mean_litter_treat.csv", row.names = FALSE)
