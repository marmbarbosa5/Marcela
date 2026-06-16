rm(list = ls())
library(readxl)
library(dplyr)
library(vegan)


BH_rest <- read_excel("~/erodibilidade/diversidade/flora_BH.xlsx")
View(BH_rest)

length(unique(BH_rest$especie))

BH_filtro_rest <- BH_rest[BH_rest$DAP > 4.77, ]
length(unique(BH_filtro_rest$especie))


#agrupei a coluna das espécies com a repetição delas para fazer uma lista de especies versus numero de ocorrencia#
freq_especies <- BH_filtro_rest %>%
  group_by(especie) %>%
  summarise(n = n()) %>%
  ungroup()

freq_especies
BH_ab <- freq_especies$n #coluna de abundâncias das espécies, extraída da tabela que agrupei acima.
View(BH_ab)

names(BH_ab) <- freq_especies$especie
shannon <- diversity(BH_ab, index = "shannon")



riqueza <- specnumber(BH_ab)
pielou <- shannon / log(riqueza)
simpson <- diversity(BH_ab, index = "simpson")


BH_fisher<-fisher.alpha(BH_ab,se=TRUE) 
bootstrap_fisher_individual <- function(BH_ab, B = 1000, seed = 123){
  # abund_vector: named numeric vector (names = espécies, values = contagens)
  species_pool <- rep(names(BH_ab), times = BH_ab)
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

res_boot <- bootstrap_fisher_individual(BH_ab, B = 1000, seed = 42)
res_boot$se
res_boot$ci

res_boot$se      # erro padrão
res_boot$ci      # intervalo de confiança 95%
res_boot$alpha_mean

