install.packages("ggplot2")
install.packages("multcomp")
install.packages("multcompView")
install.packages("ggsignif")
install.packages("metafor")
library(readxl)
library(ggplot2)
library(emmeans)
library(multcomp)
library(lme4)
library(ggsignif)
library(multcompView)

frutificacao<- read_excel("frutificacao_.xlsx")
View(frutificacao)

hist(frutificacao$taxa, main = "Distribuição", xlab = "Taxa de Frutificação")
class(frutificacao$taxa)
frutificacao$taxa<-as.numeric(frutificacao$taxa)
which(is.na(frutificacao), arr.ind = TRUE)

class(frutificacao$fruto)
frutificacao$fruto<-as.numeric(frutificacao$fruto)
mod1<-aov(fruto~trat,data=frutificacao[frutificacao$ramo == "aberto",])
summary(mod1)


ggplot(frutificacao, aes(x = trat, y = fruto)) +
  geom_boxplot(fill = "grey80", colour = "blue") +
  geom_boxplot(outlier.shape = NA) +
  scale_x_discrete() + xlab("Tratamento") +
  ylab("Frutificação") +
  geom_signif(comparisons = list(c("PA", "PN","PG")), 
              map_signif_level=TRUE)


modelo_amelia<-glmer(cbind(fruto, botao - fruto) ~ trat + FS + (1 |plot),data = frutificacao[frutificacao$ramo == "aberto",], , 
  family = "binomial"
)
summary(modelo_amelia)
amelia_trat_emmeans <- emmeans(modelo_amelia, ~ trat)
amelia_pairs<-pairs(amelia_trat_emmeans, adjust = "tukey")
summary(amelia_pairs)
emmeans_response <- summary(amelia_trat_emmeans, type = "response")



letras_tukey <- multcomp::cld(amelia_trat_emmeans , 
                              alpha = 0.05, 
                              Letters = letters)


frutificacao$taxa_frutificacao <- frutificacao$fruto / frutificacao$botao






ggplot(emmeans_response, aes(x = trat, y = df)) +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), 
                width = 0.1, color = "black") +
  geom_point(size = 2, color = "darkred") +
  labs(title = "Frutificação por Tratamento",
       x = "Tratamento",
       y = "Taxa Frutificação") +
  theme_minimal()

ggplot(emmeans_response, aes(x = trat, y = df, fill = trat)) + 
  geom_boxplot(alpha = 0.5, outlier.shape = NA) + 
  geom_point(position = position_jitter(width = 0.1), 
             size = 1.5, alpha = 0.4, color = "red") +
  geom_point(data = emmeans_response, aes(y = df, color = "Média Estimada"), 
             size = 5, shape = 18) +
  geom_errorbar(data = emmeans_response, 
                aes(ymin = asymp.LCL, ymax = asymp.UCL, color = "Média Estimada"), 
                width = 0.1, linewidth = 1) + 
  labs(title = "Distribuição Bruta e Média Ajustada (GLMM)",
       x = "Tratamento",
       y = "Taxa de Frutificação",
       color = "Resultado do Modelo") +
  scale_color_manual(values = c("Média Estimada" = "black")) +
  theme_minimal() +
  theme(legend.position = "bottom", legend.title = element_blank())






ggplot(letras_tukey, aes(x = trat, y = emmean, label = .group)) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), 
                width = 0.2, color = "black") +
  geom_point(size = 4, color = "darkblue") +
  geom_text(aes(y = upper.CL), vjust = -1, hjust = -0.5, size = 5) + 
  labs(title = "Comparações Múltiplas de Frutificação (Tukey)",
       x = "Tratamento",
       y = "Média Estimada (Log-Odds)") +
  theme_minimal()




boxplot(fruto~trat,data=frutificacao)
plot(fruto~trat,data=frutificacao)
