ER_nativa <- read_excel("~/erodibilidade/diversidade/ER_veget_nativa.xlsx")
View(ER_nativa)

length(unique(ER_nativa$NOME_CIENTIFICO))


#agrupei a coluna das espécies com a repetição delas para fazer uma lista de especies versus numero de ocorrencia#
freq_especies <- ER_nativa %>%
  group_by(NOME_CIENTIFICO) %>%
  summarise(n = n()) %>%
  ungroup()

freq_especies
ER_nat_ab <- freq_especies$n #coluna de abundâncias das espécies, extraída da tabela que agrupei acima.
View(ER_nat_ab)

ER_ab["Vismiaguianensis (Aubl.) Choisy"]
ER_ab["Vismia guianensis (Aubl.) Choisy"]

ER_ab["Tapirira guianensis Aubl."]
ER_ab["Tapiriraguianensis Aubl."]

ER_rest <- ER_rest %>% 
  mutate(
    especie = recode(especie,
                     "Vismiaguianensis (Aubl.) Choisy" = "Vismia guianensis (Aubl.) Choisy", 
                     "Tapiriraguianensis Aubl." ="Tapirira guianensis Aubl."
    )
  )

names(ER_nat_ab) <- freq_especies$NOME_CIENTIFICO
shannon <- diversity(ER_nat_ab, index = "shannon")



riqueza <- specnumber(ER_nat_ab)
pielou <- shannon / log(riqueza)
simpson <- diversity(ER_nat_ab, index = "simpson")

ER_nat_fisher<-fisher.alpha(ER_nat_ab,se=TRUE) #ele não gerou o erro padrão, devolve NA;provavelmente por ser muito baixo

#estou forçando obter por bootstrapping: 
bootstrap_fisher_individual <- function(ER_nat_ab, B = 1000, seed = 123){
  # abund_vector: named numeric vector (names = espécies, values = contagens)
  species_pool <- rep(names(ER_nat_ab), times = ER_nat_ab)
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
res_boot <- bootstrap_fisher_individual(ER_nat_ab, B = 1000, seed = 42)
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