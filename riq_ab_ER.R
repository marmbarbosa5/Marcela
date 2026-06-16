rm(list = ls())
install.packages("FSA")
library(FSA)
library(readxl)
library(dplyr)
library(rstatix)


flora_ER <- read_excel("diversidade/ER/fisher/flora_ER.xlsx")


flora_ER <- flora_ER %>% 
  mutate(
    especie = recode(especie,
                     "Vismiaguianensis (Aubl.) Choisy" = "Vismia guianensis (Aubl.) Choisy", 
                     "Tapiriraguianensis Aubl." ="Tapirira guianensis Aubl."
    )
  )

resumo_parc <- flora_ER %>% 
  group_by(tecnica, parcela) %>% 
  summarise(
    riqueza = n_distinct(especie),  # nº de espécies
    abundancia = n(),               # nº de indivíduos
    .groups = "drop"
  )

summary(resumo_parc)
table(resumo_parc$tecnica)

resumo_parc %>% 
  group_by(tecnica) %>% 
  summarise(
    shapiro_riqueza = shapiro.test(riqueza)$p.value,
    shapiro_abund = shapiro.test(abundancia)$p.value
  )

kruskal.test(riqueza ~ tecnica, data = resumo_parc)
kruskal.test(abundancia ~ tecnica, data = resumo_parc)

comparacoes_dunn <- resumo_parc %>%
  dunn_test(abundancia ~ tecnica, p.adjust.method = "bonferroni")

print(comparacoes_dunn)
resumo_parc %>% kruskal_effsize(abundancia ~ tecnica)
