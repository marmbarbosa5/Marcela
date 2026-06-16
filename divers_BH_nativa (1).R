BH_nativa <- read_excel("~/erodibilidade/diversidade/BH_veget_nativa.xlsx")
View(BH_nativa)

length(unique(BH_nativa$NOME_CIENTIFICO))
BH_filtro_nat <- BH_nativa[BH_nativa$DAP > 4.77, ]

length(unique(BH_filtro_nat$NOME_CIENTIFICO))

#agrupei a coluna das espécies com a repetição delas para fazer uma lista de especies versus numero de ocorrencia#
freq_especies <- BH_filtro_nat %>%
  group_by(NOME_CIENTIFICO) %>%
  summarise(n = n()) %>%
  ungroup()

freq_especies
BH_nat_ab <- freq_especies$n #coluna de abundâncias das espécies, extraída da tabela que agrupei acima.
View(BH_nat_ab)

BH_ab["Vismiaguianensis (Aubl.) Choisy"]
BH_ab["Vismia guianensis (Aubl.) Choisy"]

BH_ab["Tapirira guianensis Aubl."]
BH_ab["Tapiriraguianensis Aubl."]

#OV_rest <- OV_rest %>% 
#  mutate(
#   especie = recode(especie,
#                   "Vismiaguianensis (Aubl.) Choisy" = "Vismia guianensis (Aubl.) Choisy", 
#                  "Tapiriraguianensis Aubl." ="Tapirira guianensis Aubl."
#)
#)

names(BH_nat_ab) <- freq_especies$NOME_CIENTIFICO
shannon <- diversity(BH_nat_ab, index = "shannon")



riqueza <- specnumber(BH_nat_ab)
pielou <- shannon / log(riqueza)
simpson <- diversity(BH_nat_ab, index = "simpson")

BH_nat_fisher<-fisher.alpha(BH_nat_ab,se=TRUE) #ele não gerou o erro padrão, devolve NA;provavelmente por ser muito baixo

#estou forçando obter por bootstrapping: 
bootstrap_fisher_individual <- function(BH_nat_ab, B = 1000, seed = 123){
  # abund_vector: named numeric vector (names = espécies, values = contagens)
  species_pool <- rep(names(BH_nat_ab), times = BH_nat_ab)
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
res_boot <- bootstrap_fisher_individual(BH_nat_ab, B = 1000, seed = 42)
res_boot$se
res_boot$ci
hist(res_boot$alpha_boot, main = "Bootstrap Fisher's alpha", xlab = "Fisher's alpha")
abline(v = res_boot$alpha_mean, col = "blue", lwd = 2)
abline(v = fisher.alpha(BH_nat_ab), col = "red", lwd = 2, lty = 2)  # seu alpha original
legend("topright", legend = c("média bootstrap","alpha original"), col = c("blue","red"), lty = c(1,2))
O que retorna: se = erro padrão (desvio padrão das réplicas); ci = intervalo de confiança 2.5–97.5% (percentil).

res_boot$se      # erro padrão
res_boot$ci      # intervalo de confiança 95%
res_boot$alpha_mean


print(ER_ab)

#################CALCULANDO OS NUMEROS ESTIMADOS DE RIQUEZA DE CHAO############333
# 1. Instalar e carregar o pacote (faça isso apenas uma vez)
# install.packages("vegan")
library(vegan)

# 2. Criar o vetor de abundância
# Pegue apenas a coluna de número de indivíduos e garanta que seja numérica
ER_ab
abundancia_vetor <- ER_ab$No_Individuos

# Verifique o vetor
print(abundancia_vetor)

# 3. Calcular o Índice Chao1 (e outras métricas)
# O comando estimateR calcula o Chao1 e outros estimadores.
# Ele espera que os dados sejam abundâncias (sample.type = "abundance")
estimativas_riqueza <- estimateR(ER_ab,
                                 # Garante que os dados sejam tratados como abundância e não incidência
                                 sample = "abundance")

# 4. Exibir o resultado
# O Chao1 é o segundo valor listado.
print("--- Estimativas de Riqueza ---")
print(estimativas_riqueza)

# 5. Extrair o valor exato do Chao1
# O Chao1 é a segunda linha (na linha Chao1).
valor_chao1 <- estimativas_riqueza["S.chao1", 1]

cat("\nO valor estimado de Chao1 (riqueza total corrigida) é:", round(valor_chao1, 2), "espécies")