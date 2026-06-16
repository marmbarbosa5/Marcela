rm(list = ls())
library(readxl)
library(dplyr)
litter_df <- read_excel("./proc/litter_results.xlsx", 
                             sheet = "plot_litter_results")
### A coluna de interesse tem o nome muito grande. Por isso, renomeei para um nome mais curto###
names(litter_df)[8]<-"litter_ha"

### As técnicas de restauração não estão padronizadas. Aqui é necessário agrupar com os nomes corretos###
unique(litter_df$restorationTechnique)

litter_df<-litter_df %>%
  mutate(
    restorationTechnique = recode(
      restorationTechnique,
      "ARN_1" = "ARN",
      "ARN_2" = "ARN",
      "BRNY_SG" = "BRN",
      "BRNYC_CG"  = "BRN",
       "BRNYC_SG" = "BRN", 
      "BRNYCR_SG" = "BRN",
      "MRNDR" = "MRN",
      "MRND_2" = "MRN",
      "MRND_1" ="MRN"
    )
  )

##Para calcular a média de serrapilheira por tratamento###
resultado_ARN <- litter_df %>%
  filter(restorationTechnique == "ARN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_MRN <- litter_df %>%
  filter(restorationTechnique == "MRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_BRN <- litter_df %>%
  filter(restorationTechnique == "BRN") %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

resultado_ER <- litter_df %>%
  filter(restorationTechnique %in% c("ARN","BRN", "MRN")) %>% 
  summarize(media_valor = mean(litter_ha, na.rm = TRUE))

total_fazenda <- litter_df %>%
  summarize(soma_total = sum(litter_ha, na.rm = TRUE),
    media_geral = mean(litter_ha, na.rm = TRUE))

print(total_fazenda)

## Para agrupar os resultados de cada tratamento em uma única saída###
tabela_resultados <- litter_df %>%
  group_by(restorationTechnique) %>%
  summarize(
    media_mg_ha = mean(litter_ha, na.rm = TRUE),
    n_amostras = n()
  )
write.csv(tabela_resultados, "./outputs/ER_mean_litter_treat.csv", row.names = FALSE)
