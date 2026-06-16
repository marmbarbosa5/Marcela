#limpando a memória do workspace:
rm(list = ls())

####Pacotes necessarios####

install.packages("dplyr")
install.packages("tidyr")
install.packages("writexl")
install.packages("metafor")
install.packages("dotwhisker")
install.packages("gplots")
install.packages("Rmisc")

library(dplyr)
library(tidyr)
library(writexl)
library(metafor)
library(dotwhisker)
library(gplots)
library(Rmisc)
library(ggplot2)

####Carregando arquivos####
setwd("C:\\Users\\Karine\\Documents\\frutos")
dir()
dados <- read.table("frutos.txt", h=T)

str(dados)
summary(dados)

dados$local <- as.factor(dados$local)
dados$manejo <- as.factor(dados$manejo)
dados$ano <- as.factor(dados$ano)

str(dados)

#####-----------DÉFICIT-------------#####

####Suplementação - Natural####

#escalc: Esta função é usada para calcular tamanhos de efeito. -> Calcular odds ratio (OR) ###Pacote metafor###

#append = TRUE: Indica que os resultados devem ser anexados ao quadro de dados fornecido no argumento data.

#to="if0all": Especifica que os resultados devem ser adicionados à última linha do quadro de dados.

#add=1: É usado para adicionar uma constante a todas as células na tabela de contingência para evitar divisão por zero ao calcular o odds ratio.

#vtype="UB": Especifica o tipo de variância a ser calculada, neste caso, "variância não tendenciosa".

es_sup1<-escalc(measure ="OR", ai=frutos_suplementacao, bi=naofrutos_suplementacao, ci=frutos_natural, di=naofrutos_natural, data = dados, append = TRUE, to="if0all", add=1, vtype="UB")
#es_sup1$yi
#es_sup1$vi

#realiza uma meta-análise (rma) de odds ratios usando o método de efeitos aleatórios(method="REML")

#rma(): Esta é a função principal usada para realizar a meta-análise. "rma" significa "random-effects meta-analysis". A meta-análise de efeitos aleatórios é usada quando há heterogeneidade entre os estudos incluídos na análise.

#measure = "OR": Especifica que a meta-análise será realizada com odds ratios (ORs). Esta é a medida do tamanho do efeito que está sendo analisada.

rf_sup1<-rma(measure = "OR", ai=frutos_suplementacao, bi=naofrutos_suplementacao, ci=frutos_natural, di=naofrutos_natural, data = dados, method="REML")

####Manejo como moderador####

#mods= ~ factor(manejo) -1: Este argumento especifica o modelo a ser ajustado na meta-análise. Aqui, manejo é uma variável categórica que provavelmente representa diferentes grupos de manejo ou tratamentos. O -1 indica que não queremos um intercepto no modelo.

#data=dados: Especifica o conjunto de dados a ser usado para a análise. Presumivelmente, dados é o nome do seu conjunto de dados.

#vtype="UB": Este argumento especifica o tipo de variância a ser usada nos cálculos. "UB" refere-se à "variância não tendenciosa".

#method="REML": Especifica o método de estimativa dos parâmetros do modelo. "REML" significa "restricted maximum likelihood".

#weighted=TRUE: Indica se a meta-análise deve ser ponderada pela inversa da variância.

#knha=FALSE: Controla se o método de Knapp-Hartung deve ser aplicado. Aqui, está definido como falso, o que significa que o método não será aplicado.

#level=95: Define o nível de confiança para os intervalos de confiança (nesse caso, 95%).

#digits=4: Define o número de dígitos para arredondamento nos resultados.

rma_sup1<-rma(yi=es_sup1$yi, vi=es_sup1$vi, mods= ~ factor(manejo) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)
forest(rma_sup1)
plot(rma_sup1, qqplot=TRUE)

#a função tidy() do pacote broom para converter os resultados da análise em um formato mais limpo e organizado, armazenando-os no objeto m1_sup1. Isso facilita a visualização e interpretação dos resultados da meta-análise.

m1_sup1 <- broom::tidy(rma_sup1)

m1_sup1 <- m1_sup1 %>%
  mutate(ci.lb = rma_sup1$ci.lb, ci.ub = rma_sup1$ci.ub)

m1_sup1

###Estimate do modelo de manejo como moderador
dwplot(m1_sup1) %>%
  relabel_predictors(
    c(
      "factor(manejo)convencional" = "Convencional",
      "factor(manejo)organico" = "Orgânico" ))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Manejo",
       title = "Déficit")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")

pd <- position_dodge(0.2)

ggplot(m1_sup1, aes(x=c("Convencional", "Orgânico"), y=estimate)) + 
  geom_errorbar(aes(ymin=ci.lb, ymax=ci.ub), width=.1, position=pd) +
  geom_line(position=pd) +
  geom_point(position=pd, size=3, shape=21, fill="white")+
  xlab("Manejo") +
  ylab("Tamanho de efeito da taxa de frutificação")+
  ggtitle("Déficit de polinização")+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5, size = 16), legend.title.align=0.5)

####LOCAL como moderador####
rma_sup2<-rma(yi=es_sup1$yi, vi=es_sup1$vi, mods= ~ factor(local) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)
confint(rma_sup2)
coef.rma(rma_sup2)

###Estimate do modelo de manejo como moderador
m2_sup2 <- broom::tidy(rma_sup2)

dwplot(m2_sup2) %>%
  relabel_predictors(
    c(
      "factor(local)alta_vista" = "Alta Vista",
      "factor(local)brasileiro" = "Brasileiro",
      "factor(local)capoeirinha" = "Capoeirinha", 
      "factor(local)conquista" = "Conquista",
      "factor(local)diamantina" = "Diamantina",
      "factor(local)fortaleza" = "Fortaleza",
      "factor(local)frasqueti" = "Frasqueti",
      "factor(local)kono" = "Kono",
      "factor(local)recanto" = "Recanto",
      "factor(local)santa_clara" = "Santa Clara",
      "factor(local)santa_cruz" = "Santa Cruz",
      "factor(local)santo_andre" = "Santo André",
      "factor(local)santo_antonio" = "Santo Antônio", 
      "factor(local)saragoca" = "Saragoça"))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Local",
       title = "Déficit")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")+
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.4))

pd <- position_dodge(0.2)

ggplot(m2_sup2 , aes(x=c("Alta Vista", "Brasileiro", "Capoeirinha", "Conquista", "Diamantina", "Fortaleza", "Frasqueti", "Kono", "Recanto", "Santa Clara", "Santa Cruz", "Santo André", "Santo Antônio", "Saragoça"), y=c(0.880, -0.295, -0.192, 0.355, 0.232, 0.869, -0.399, 0.040, 0.447, 0.757, 0.312, 0.340, -0.250, -0.120))) + 
  
geom_errorbar(aes(ymin=c((0.880-0.319),(-0.295-0.553), (-0.192-0.415), (0.355-0.442), (0.232-0.275), (0.869-0.318), (-0.399-0.564), (0.040-0.571), (0.447-0.248), (0.757-0.344), (0.312-0.408), (0.340-0.279), (-0.250-0.544), (-0.120-0.568))), ymax=c((0.880+0.319),(-0.295+0.553), (-0.192+0.415), (0.355+0.442), (0.232+0.275), (0.869+0.318), (-0.399+0.564), (0.040+0.571), ((0.447+0.248)), (0.757+0.344), (0.312+0.408), (0.340+0.279), (-0.250+0.544), (-0.120+0.568)), width=.1, position=pd)+
  geom_line(position=pd) +
  geom_point(position=pd, size=3, shape=21, fill="white")+ 
  xlab("Local") +
  ylab("Estimate") +
  expand_limits(y=-1)+
  ggtitle("Tamanho de efeito de déficit de polinização") +
  theme_classic()+
  #geom_label(aes(x = 2.3, y = 2, label = "p < 0.0002"), fill = "lightgrey")+
  theme(plot.title = element_text(hjust = 0.5, size = 16))+
  scale_y_continuous(expand = c(0.5, -0.5))+
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.4))


####ANO como moderador####
rma_sup3<-rma(yi=es_sup1$yi, vi=es_sup1$vi, mods= ~ factor(ano) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)

m3_sup3 <- broom::tidy(rma_sup3)

dwplot(m3_sup3) %>%
  relabel_predictors(
    c(
      "factor(ano)2019" = "2019",
      "factor(ano)2020" = "2020",
      "factor(ano)2021" = "2021"))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Ano",
       title = "Déficit")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")+
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.4))

###LOCAL e ANO como moderadores####
rma_sup3<-rma(yi=es_sup1$yi, vi=es_sup1$vi, mods= ~ factor(local)*factor(ano) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)
rma_sup3
#confint(rma_sup3)
#coef.rma(rma_sup3)

dados <- dados %>%
  unite(
    col = "Loc_Ano",
    c("local", "ano"),
    sep = "_", remove=FALSE
  )
View(dados)

es_sup1<-escalc(measure ="OR", ai=frutos_suplementacao, bi=naofrutos_suplementacao, ci=frutos_natural, di=naofrutos_natural, data = dados, append = TRUE, to="if0all", add=1, vtype="UB")

View(es_sup1)

rma_sup4<-rma(yi=es_sup1$yi, vi=es_sup1$vi, mods= ~ factor(Loc_Ano) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)

m4_sup4 <- broom::tidy(rma_sup4)
m4_sup4 <- m4_sup4 %>%
  mutate(ci.lb = rma_sup4$ci.lb, ci.ub = rma_sup4$ci.ub)

m4_sup4

###USAR ESTIMATE

dwplot(m4_sup4) %>%
  relabel_predictors(
    c(
      "factor(Loc_Ano)alta_vista_2019" = "Alta Vista 2019",
      "factor(Loc_Ano)alta_vista_2020" = "Alta Vista 2020", 
      "factor(Loc_Ano)brasileiro_2019" = "Brasileiro 2019", 
      "factor(Loc_Ano)capoeirinha_2019" = "Capoeirinha 2019", 
      "factor(Loc_Ano)conquista_2019" = "Conquista 2019",
      "factor(Loc_Ano)diamantina_2019" = "Diamantina 2019",
      "factor(Loc_Ano)diamantina_2020" = "Diamantina 2020", 
      "factor(Loc_Ano)fortaleza_2019" = "Fortaleza 2019",
      "factor(Loc_Ano)fortaleza_2020" = "Fortaleza 2020",
      "factor(Loc_Ano)frasqueti_2019" = "Frasqueti 2019",
      "factor(Loc_Ano)kono_2019"= "Kono 2019",
      "factor(Loc_Ano)recanto_2019" = "Recanto 2019",
      "factor(Loc_Ano)recanto_2020" = "Recanto 2020", 
      "factor(Loc_Ano)recanto_2021" = "Recanto 2021", 
      "factor(Loc_Ano)santa_clara_2019" = "Santa Clara 2019",
      "factor(Loc_Ano)santa_clara_2021"= " Santa Clara 2021",
      "factor(Loc_Ano)santa_cruz_2019" = "Santa Cruz 2019",
      "factor(Loc_Ano)santo_andre_2019" = "Santo André 2019", 
      "factor(Loc_Ano)santo_andre_2020" = "Santo André 2020",
      "factor(Loc_Ano)santo_andre_2021"= "Santo André 2021", 
      "factor(Loc_Ano)santo_antonio_2019" = "Santo Antônio 2019", 
      "factor(Loc_Ano)saragoca_2019" = "Saragoça 2019"))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Local+Ano",
       title = "Déficit")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")+
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.4))

# Separando os dados por ano
m4_sup4 <- m4_sup4 %>%
  mutate(ano = factor(gsub(".*_", "", term)))%>%
  mutate(local = c("Alta Vista", "Alta Vista", "Brasileiro", "Capoerinha", "Conquista", "Diamantina", "Diamantina", "*Fortaleza", "*Fortaleza", "Frasqueti", "Kono", "Recanto", "Recanto","Recanto", "*Santa Clara", "*Santa Clara", "Santa Cruz", "*Santo André", "*Santo André", "*Santo André", "Santo Antônio", "Saragoça"))


pd <- position_dodge(0.2)

ggplot(m4_sup4, aes(x=local, y=estimate, fill = ano, color =  ano)) + 
  geom_errorbar(aes(ymin=ci.lb, ymax=ci.ub), width=.1, position=pd) +
  geom_line(position=pd) +
  geom_point(position=pd)+
  xlab("Local") +
  ylab("Tamanho de efeito da taxa de frutificação") +
  ggtitle("Déficit de polinização")+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5, size = 16), legend.title.align=0.5, axis.text.x = element_text(angle = 60, hjust=1))+
  scale_color_manual(values=c("#999999", "#E69F00", "#99CC66"))+
  guides(fill= guide_legend(title="Ano"),
         colour= guide_legend(title="Ano"))+
  geom_hline(yintercept = 0, color = "darkred")

#####-----------INCREMENTO-----------#####

es_inc<-escalc(measure ="OR", ai=frutos_natural, bi=naofrutos_natural, ci=frutos_exclusao, di=naofrutos_exclusao, data = dados, append = TRUE, to="if0all", add=1, vtype="UB")
es_inc$yi
es_inc$vi

rf1_inc1<-rma(measure = "OR", ai=frutos_natural, bi=naofrutos_natural, ci=frutos_exclusao, di=naofrutos_exclusao, data = dados, method="REML")

####Manejo como moderador####
rma_inc1<-rma(yi=es_inc$yi, vi=es_inc$vi, mods= ~ factor(manejo) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)
confint(rma_inc1)
rma_inc1
forest(rma_inc1)
plot(rma_inc1, qqplot=TRUE)

##Estimate do modelo de manejo como moderador
m1_inc1 <- broom::tidy(rma_inc1)
m1_inc1 <- m1_inc1 %>%
  mutate(ci.lb = rma_inc1$ci.lb, ci.ub = rma_inc1$ci.ub)

m1_inc1

dwplot(m1_inc1) %>%
  relabel_predictors(
    c(
      "factor(manejo)convencional" = "Convencional",
      "factor(manejo)organico" = "Orgânico" ))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Manejo",
       title = "Incremento")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")

pd <- position_dodge(0.2)

ggplot(m1_inc1 , aes(x=c("Convencional", "Orgânico"), y= estimate)) + 
  geom_errorbar(aes(ymin=ci.lb, ymax=ci.ub), width=.1, position=pd) +
  geom_line(position=pd) +
  geom_point(position=pd, size=3, shape=21, fill="white")+ 
  xlab("Manejo") +
  ylab("Tamanho de efeito da taxa de frutificação") +
  #expand_limits(y=0)+
  ggtitle("Incremento na produção com polinização") +
  theme_classic()+
  #geom_label(aes(x = 2.2, y = 0.75, label = "p  < 0.0001"), fill = "lightgrey")+
  theme(plot.title = element_text(hjust = 0.5, size = 16))#+
  #scale_y_continuous(breaks= c(0, 0.25, 0.50, 0.75, 1), labels = c("0.00", "0.25", "0.50", "0.75", "1.00"))#+
  #scale_y_continuous(expand = c(0, 0))

####LOCAL e ANO como moderadores####
dados <- dados %>%
  unite(
    col = "Loc_Ano",
    c("local", "ano"),
    sep = "_", remove=FALSE
  )

es_inc<-escalc(measure ="OR", ai=frutos_natural, bi=naofrutos_natural, ci=frutos_exclusao, di=naofrutos_exclusao, data = dados, append = TRUE, to="if0all", add=1, vtype="UB")

rma_inc3<-rma(yi=es_inc$yi, vi=es_inc$vi, mods= ~ factor(Loc_Ano) -1, data=dados, vtype="UB", method="REML", weighted=TRUE, knha=FALSE, level=95, digits=4)

rma_inc3

###USAR ESTIMATE

m2_inc2 <- broom::tidy(rma_inc3)
m2_inc2 <- m2_inc2 %>%
  mutate(ci.lb = rma_inc3$ci.lb, ci.ub = rma_inc3$ci.ub)

m2_inc2

dwplot(m2_inc2) %>%
  relabel_predictors(
    c(
      "factor(Loc_Ano)alta_vista_2019" = "Alta Vista 2019",
      "factor(Loc_Ano)alta_vista_2020" = "Alta Vista 2020", 
      "factor(Loc_Ano)brasileiro_2019" = "Brasileiro 2019", 
      "factor(Loc_Ano)capoeirinha_2019" = "Capoeirinha 2019",
      "factor(Loc_Ano)capoeirinha_2021"= "Capoeirinha 2021",
      "factor(Loc_Ano)conquista_2019" = "Conquista 2019",
      "factor(Loc_Ano)conquista_2020" = "Conquista 2020",
      "factor(Loc_Ano)diamantina_2019" = "Diamantina 2019",
      "factor(Loc_Ano)diamantina_2020" = "Diamantina 2020", 
      "factor(Loc_Ano)fortaleza_2019" = "Fortaleza 2019",
      "factor(Loc_Ano)fortaleza_2020" = "Fortaleza 2020",
      "factor(Loc_Ano)fortaleza_2021" = "Fortaleza 2021",
      "factor(Loc_Ano)frasqueti_2019" = "Frasqueti 2019",
      "factor(Loc_Ano)kono_2019"= "Kono 2019",
      "factor(Loc_Ano)recanto_2019" = "Recanto 2019",
      "factor(Loc_Ano)recanto_2020" = "Recanto 2020", 
      "factor(Loc_Ano)recanto_2021" = "Recanto 2021", 
      "factor(Loc_Ano)santa_clara_2019" = "Santa Clara 2019",
      "factor(Loc_Ano)santa_clara_2020" = "Santa Clara 2020",
      "factor(Loc_Ano)santa_clara_2021"= " Santa Clara 2021",
      "factor(Loc_Ano)santa_cruz_2019" = "Santa Cruz 2019",
      "factor(Loc_Ano)santa_cruz_2020" = "Santa Cruz 2020",
      "factor(Loc_Ano)santo_andre_2019" = "Santo André 2019", 
      "factor(Loc_Ano)santo_andre_2020" = "Santo André 2020",
      "factor(Loc_Ano)santo_andre_2021"= "Santo André 2021", 
      "factor(Loc_Ano)santo_antonio_2019" = "Santo Antônio 2019", 
      "factor(Loc_Ano)saragoca_2019" = "Saragoça 2019" ))+
  coord_flip() + 
  theme_classic() + 
  labs(x="Estimate",
       y="Local+Ano",
       title = "Incremento")+
  theme(plot.title = element_text(hjust=0.5, face="bold"),
        legend.position = "none")+
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.4))

# Separando os dados por ano
m2_inc2 <- m2_inc2 %>%
  mutate(ano = factor(gsub(".*_", "", term)))%>%
  mutate(local = c("Alta Vista", "Alta Vista", "Brasileiro", "Capoerinha", "Capoerinha", "Conquista", "Conquista", "Diamantina", "Diamantina", "*Fortaleza", "*Fortaleza", "*Fortaleza", "Frasqueti", "Kono", "Recanto", "Recanto","Recanto", "*Santa Clara", "*Santa Clara","*Santa Clara", "Santa Cruz", "Santa Cruz", "*Santo André", "*Santo André", "*Santo André", "Santo Antônio", "Saragoça"))


pd <- position_dodge(0.2)

ggplot(m2_inc2, aes(x=local, y=estimate, fill = ano, color =  ano)) + 
  geom_errorbar(aes(ymin=ci.lb, ymax=ci.ub), width=.1, position=pd) +
  geom_line(position=pd) +
  geom_point(position=pd)+
  xlab("Local") +
  ylab("Tamanho de efeito da taxa de frutificação") +
  ggtitle("Incremento na produção com polinização")+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5, size = 16), legend.title.align=0.5, axis.text.x = element_text(angle = 60, hjust=1))+
  scale_color_manual(values=c("#999999", "#E69F00", "#99CC66"))+
  guides(fill= guide_legend(title="Ano"),
         colour= guide_legend(title="Ano"))+
  geom_hline(yintercept = 0, color = "darkred")


###############################NÃO UTILIZADO###################################
ggplot(m1_sup1 , aes(x=c("Convencional", "Orgânico"), y=c(0.254, 0.647))) + 
geom_errorbar(aes(ymin=c((0.254-0.113),(0.647-0.194)), ymax=c((0.254+0.113),(0.647+0.194))), width=.1, position=pd) +
  geom_line(position=pd) +
  geom_point(position=pd, size=3, shape=21, fill="white")+ 
  xlab("Tipo de Manejo") +
  ylab("Estimate") +
  expand_limits(y=0)+
  ggtitle("Tamanho de efeito de déficit de polinização") +
  theme_classic()+
  geom_label(aes(x = 2.3, y = 1, label = "p < 0.0002"), fill = "lightgrey")+
  theme(plot.title = element_text(hjust = 0.5, size = 16))+
  scale_y_continuous(expand = c(0, 0))
