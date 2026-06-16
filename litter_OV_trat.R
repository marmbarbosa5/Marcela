rm(list = ls())
library(readxl)
library(dplyr)

litter_OV <- read_excel("./proc/litter_results_ouroverde_BH.xlsx", 
                                          sheet = "OV")
#View(litter_OV)



### A coluna de interesse tem o nome muito grande. Por isso, renomeei para um nome mais curto###
names(litter_OV)[8]<-"litter_ha"

### As técnicas de restauração não estão padronizadas. Aqui é necessário agrupar com os nomes corretos###
#unique(litter_df$restorationTechnique)

litter_OV<-litter_OV %>%
  mutate(
    restorationTechnique = recode(
      restorationTechnique,
      "BRNC" = "BRN",
      "BRNYCR"  = "BRN",
      "BRNY_100_1" = "BRN", 
      "BRNY_100_2" = "BRN",
      "MRND" = "MRN"
    )
  )

##Para calcular a média de serrapilheira por tratamento###
resultado_ARN <- litter_OV %>%
  filter(restorationTechnique == "ARN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_MRN <- litter_OV %>%
  filter(restorationTechnique == "MRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_BRN <- litter_OV %>%
  filter(restorationTechnique == "BRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_OV <- litter_OV %>%
  filter(restorationTechnique %in% c("ARN","BRN", "MRN")) %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

total_fazenda <- litter_OV %>%
  summarize(soma_total = sum(litter_ha, na.rm = TRUE),
            media_geral = mean(litter_ha, na.rm = TRUE))

print(total_fazenda)

## Para agrupar os resultados de cada tratamento em uma única saída###
tabela_resultados <- litter_OV %>%
  group_by(restorationTechnique) %>%
  summarize(
    media_mg_ha = mean(litter_ha, na.rm = TRUE),
    n_amostras = n()
  )

write.csv(tabela_resultados, "./outputs/OV_mean_litter_treat.csv", row.names = FALSE)
