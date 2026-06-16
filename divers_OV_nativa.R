OV_nativa <- read_excel("~/erodibilidade/diversidade/OV_veget_nativa.xlsx")
View(OV_nativa)

length(unique(OV_nativa$NOME_CIENTIFICO))
OV_filtro <- OV_nativa[OV_nativa$DAP_cm > 4.77, ]

#agrupei a coluna das espécies com a repetição delas para fazer uma lista de especies versus numero de ocorrencia#
freq_especies <- OV_filtro %>%
  group_by(NOME_CIENTIFICO) %>%
  summarise(n = n()) %>%
  ungroup()

freq_especies
OV_nat_ab <- freq_especies$n #coluna de abundâncias das espécies, extraída da tabela que agrupei acima.
View(OV_nat_ab)

OV_ab["Vismiaguianensis (Aubl.) Choisy"]
OV_ab["Vismia guianensis (Aubl.) Choisy"]

OV_ab["Tapirira guianensis Aubl."]
OV_ab["Tapiriraguianensis Aubl."]

#OV_rest <- OV_rest %>% 
#  mutate(
 #   especie = recode(especie,
  #                   "Vismiaguianensis (Aubl.) Choisy" = "Vismia guianensis (Aubl.) Choisy", 
   #                  "Tapiriraguianensis Aubl." ="Tapirira guianensis Aubl."
    #)
  #)

names(OV_nat_ab) <- freq_especies$NOME_CIENTIFICO
shannon <- diversity(OV_nat_ab, index = "shannon")



OV_riqueza <- specnumber(OV_nat_ab)
pielou <- shannon / log(riqueza)
simpson <- diversity(OV_nat_ab, index = "simpson")

OV_nat_fisher<-fisher.alpha(OV_nat_ab,se=TRUE) #ele não gerou o erro padrão, devolve NA;provavelmente por ser muito baixo

#estou forçando obter por bootstrapping: 
bootstrap_fisher_individual <- function(OV_nat_ab, B = 1000, seed = 123){
  # abund_vector: named numeric vector (names = espécies, values = contagens)
  species_pool <- rep(names(OV_nat_ab), times = OV_nat_ab)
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
res_boot <- bootstrap_fisher_individual(OV_nat_ab, B = 1000, seed = 42)
res_boot$se
res_boot$ci
hist(res_boot$alpha_boot, main = "Bootstrap Fisher's alpha", xlab = "Fisher's alpha")
abline(v = res_boot$alpha_mean, col = "blue", lwd = 2)
abline(v = fisher.alpha(ER_nat_ab), col = "red", lwd = 2, lty = 2)  # seu alpha original
legend("topright", legend = c("média bootstrap","alpha original"), col = c("blue","red"), lty = c(1,2))
O que retorna: se = erro padrão (desvio padrão das réplicas); ci = intervalo de confiança 2.5–97.5% (percentil).

res_boot$se      # erro padrão
res_boot$ci      # intervalo de confiança 95%
res_boot$alpha_mean


