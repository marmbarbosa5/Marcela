OV_filtro <- OV_rest[OV_rest$DAP > 4.77, ]

OV_freq_spp_trat <- OV_filtro %>%
  group_by(tecnica, especie) %>%
  summarise(abundancia = n(), .groups = "drop")
View(OV_freq_spp_trat)
unique(OV_freq_spp_trat$tecnica)

OV_freq_spp_trat <- OV_freq_spp_trat %>%
  mutate(
    tecnica = recode(
      tecnica,
      "BRNY_100" = "BRN",
     "BRNY_C" = "BRN",
     "BRNY_CCR" = "BRN",
     "MRNdro" = "MRN",
     "MRNdroCR" = "MRN",
     "MRNmecIN" = "MRN"
         )
  )
length(unique(OV_filtro$especie))

vec_BRN <- OV_freq_spp_trat %>%
  filter(tecnica == "BRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

res_boot_BRN <- bootstrap_fisher_individual(vec_BRN, B = 1000, seed = 42)
res_boot_BRN$se
res_boot_BRN$ci

OV_fisher_BRN<-fisher.alpha(vec_BRN,se=TRUE)


######################################################3
vec_MRN <- OV_freq_spp_trat %>%
  filter(tecnica == "MRN") %>%
  select(especie, abundancia) %>%
  tibble::deframe()

res_boot_MRN <- bootstrap_fisher_individual(vec_MRN, B = 1000, seed = 42)
res_boot_MRN$se
res_boot_MRN$ci

OV_fisher_MRN<-fisher.alpha(vec_MRN,se=TRUE)
