####################### Filtrar por DAP>4.77 #######################
rm(list = ls())
library(readxl)
library(dplyr)
library(vegan)
BH_rest <- read_excel("~/erodibilidade/diversidade/BH/flora_BH.xlsx")
length(unique(BH_rest$especie))

BH_filtro <- BH_rest %>%
  filter(DAP>4.77)
View(BH_filtro)

BH_freq_spp_trat <- BH_filtro %>%
  group_by(tecnica, especie) %>%
  summarise(abundancia = n(), .groups = "drop")
View(BH_freq_spp_trat)
length(unique(BH_freq_spp_trat$especie))

unique(BH_freq_spp_trat$tecnica)


BH_freq_spp_trat <- BH_freq_spp_trat %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNY_100" = "BRN",
      "BRNYC" = "BRN",
      "MRNdro_mudas" = "MRN",
      "MRNmecIN" = "MRN",
      "MRNdro_sementes" = "MRN",
      "MRNdro_sem_intervencao" = "MRN"
    )
  )


vec_MRN_BH <- BH_freq_spp_trat %>%
  filter(tecnica == "MRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

vec_MRN_BH_fisher<-fisher.alpha(vec_MRN_BH,se=TRUE)

res_boot_MRN_BH<- bootstrap_fisher_individual(vec_MRN_BH, B = 1000, seed = 42)
res_boot_MRN_BH$se
res_boot_MRN_BH$ci


vec_BRN_BH <- BH_freq_spp_trat %>%
  filter(tecnica == "BRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

length(vec_BRN_BH)
length(vec_MRN_BH)


vec_BRN_BH_fisher<-fisher.alpha(vec_BRN_BH,se=TRUE)

res_boot_BRN_BH<- bootstrap_fisher_individual(vec_BRN_BH, B = 1000, seed = 42)
res_boot_BRN_BH$se
res_boot_BRN_BH$ci

