####################### Filtrar por DAP<10 #######################
rm(list = ls())
library(readxl)
library(dplyr)
library(vegan)

ER_rest <- read_excel("~/erodibilidade/diversidade/ER/flora_ER.xlsx")

View(ER_rest)
ER_filtro <- ER_rest %>%
  filter(DAP_classe == "<10")
View(ER_filtro)

ER_freq_spp_trat$abundancia<-as.numeric(ER_freq_spp_trat$abundancia)
class(ER_freq_spp_trat$abundancia)

ER_freq_spp_trat <- ER_filtro %>%
  group_by(tecnica, especie) %>%
  summarise(abundancia = n(), .groups = "drop")
View(freq_especies_tecnica)

ARN_abund <- ER_freq_spp_trat %>%
  filter(tecnica == "ARN") %>%
  pull(abundancia)

MRN_abund <- ER_freq_spp_trat %>%
  filter(tecnica == "MRN") %>%
  pull(abundancia)

BRN_abund <- ER_freq_spp_trat %>%
  filter(tecnica == "BRN") %>%
  pull(abundancia)

resultado_fisher_tec <- ER_freq_spp_trat %>%
  group_by(tecnica) %>%
  summarise(
    fisher_alpha = fisher.alpha(abundancia)
  )

vec_ARN <- ER_freq_spp_trat %>%
  filter(tecnica == "ARN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

length(ARN_abund)
length(vec_ARN)

res_boot_ARN <- bootstrap_fisher_individual(vec_ARN, B = 1000, seed = 42)
res_boot_ARN$se
res_boot_ARN$ci

ER_fisher_ARN_menor_10<-fisher.alpha(vec_ARN,se=TRUE)


vec_MRN <- ER_freq_spp_trat %>%
  filter(tecnica == "MRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

ER_fisher_MRN_menor_10<-fisher.alpha(vec_MRN,se=TRUE)
res_boot_MRN <- bootstrap_fisher_individual(vec_MRN, B = 1000, seed = 42)
res_boot_MRN$se
res_boot_MRN$ci

vec_BRN <- ER_freq_spp_trat %>%
  filter(tecnica == "BRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

ER_fisher_BRN_menor_10<-fisher.alpha(vec_BRN,se=TRUE)
res_boot_BRN <- bootstrap_fisher_individual(vec_BRN, B = 1000, seed = 42)
res_boot_BRN$se
res_boot_BRN$ci
