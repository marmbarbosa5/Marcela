rm(list = ls())
library(readxl)
library(dplyr)
library(vegan)


OV_rest <- read_excel("~/erodibilidade/diversidade/OV/flora_OV.xlsx")
View(OV_rest)


OV_filtro <- OV_rest[OV_rest$DAP > 4.77, ]


length(unique(OV_filtro$especie))


#agrupei a coluna das espécies com a repetição delas para fazer uma lista de especies versus numero de ocorrencia#
freq_especies <- OV_filtro %>%
  group_by(especie) %>%
  summarise(n = n()) %>%
  ungroup()

freq_especies
OV_ab <- freq_especies$n #coluna de abundâncias das espécies, extraída da tabela que agrupei acima.
View(OV_ab)

names(OV_ab) <- freq_especies$especie
shannon <- diversity(OV_ab, index = "shannon")
length(unique(OV_ab$especie))

riqueza <- specnumber(OV_ab)
pielou <- shannon / log(riqueza)
simpson <- diversity(OV_ab, index = "simpson")

OV_fisher<-fisher.alpha(OV_ab,se=TRUE) 

bootstrap_fisher_individual <- function(OV_ab, B = 1000, seed = 123){
  # abund_vector: named numeric vector (names = espécies, values = contagens)
  species_pool <- rep(names(OV_ab), times = OV_ab)
  N <- length(species_pool)
  res <- numeric(B)
  set.seed(seed)
  for(i in seq_len(B)){
    samp <- sample(species_pool, size = N, replace = TRUE)   # resample indivíduos
    tab  <- as.integer(table(samp))                          # abundâncias por espécie na réplica
    res[i] <- fisher.alpha(tab)
  }
  se  <- sd(res, na.rm = TRUE)
  ci  <- quantile(res, probs = c(0.025, 0.975), na.rm = TRUE)
  out <- list(alpha_boot = res, alpha_mean = mean(res, na.rm=TRUE), se = se, ci = ci)
  return(out)
}

# Uso (exemplo):
# supõe que ER_ab já exista no ambiente
res_boot <- bootstrap_fisher_individual(OV_ab, B = 1000, seed = 42)
res_boot$se
res_boot$ci

res_boot$se      # erro padrão
res_boot$ci      # intervalo de confiança 95%
res_boot$alpha_mean








