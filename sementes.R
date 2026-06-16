getwd()
library(readr)
seeds <- read_delim("sementes.csv", delim = ";", 
                       escape_double = FALSE, trim_ws = TRUE)

seeds<-as.data.frame(seeds)

View(sementes)
class(sementes$`peso 3`)
sementes$`peso 3`<-as.numeric(sementes$`peso 3`)

seeds_amelia <- glmer(
  sementes ~ trat + (1|posicao) + (1|ramo),data = seeds, family = "poisson")

summary(seeds_amelia)
seeds_amelia_emmeans <- emmeans(seeds_amelia, ~ trat)
seeds_pairs<-pairs(seeds_amelia_emmeans, adjust = "tukey")
summary(seeds_pairs)


#library(readr)
qual_seeds <- read_delim("sementes.csv", 
                         delim = ";", escape_double = FALSE, trim_ws = TRUE)
class(qual_seeds)

moca_model <- glmer(moca ~ trat+ (1|ramo), data = qual_seeds, family = "poisson")
summary(moca_model)
moca_posthoc <- emmeans(moca_model, pairwise ~ trat, type = "response")
summary(moca_posthoc)

qual_seeds<-as.data.frame(qual_seeds)

moca_response<-summary(moca_posthoc, type="response")


ggplot(moca_posthoc, aes(x = trat, y = df)) +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), 
                width = 0.1, color = "black") +
  geom_point(size = 2, color = "darkred") +
  labs(title = "Formação de moca por Tratamento",
       x = "Tratamento",
       y = "Mocas formadas") +
  theme_minimal()


nmoca_model <- glm(nao_moca ~ trat, data = qual_seeds, family = "poisson")
summary(nmoca_model)
nmoca_posthoc <- emmeans(nmoca_model, pairwise ~ trat, type = "response")
summary(nmoca_posthoc)
