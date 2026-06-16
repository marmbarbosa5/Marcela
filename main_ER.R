library(readxl)
library(readr)

source("./scripts/calc_dens.R")
source("./scripts/wrap_dens.R")
source("./scripts/sum_treat.R")
source("./scripts/params_AM.R")

# Controla qual planilha usar (a da área restaurada ou a da área de veg. nativa)
#use_rest = T

if (use_rest){
  area_prt = "rest"
  input_file = "./inputs/ER/LOAD_RESULTADOS_restauracao.xlsx"
} else {
  area_prt = "natveg"
  input_file = "./inputs/ER/LOAD_RESULTADOS_veg_nativa.xlsx"
}

#carregando dados da restauracao 
#dados_ER = dados de monitoramento da restauracao Entre Rios
dados_ER <- as.data.frame(read_excel(input_file, sheet = "LEV_FUSTES"))
#summary(dados_ER$scientificNameID)
#summary(dados_ER$PLAQUETA)

#carregando informação das spp do CNFlora
spp_flora <- read_csv("./inputs/CNCFLORA-Lista-Taxon-65313e8c-6e27-4440-b138-00bc0e3255b2.csv")

#criando um subset do spp flora apenas com linhas que estão em dados_ER
spp_floraclean<-spp_flora[which(spp_flora$`Nome Científico` %in% dados_ER$NOME_CIENTIFICO ),]
write.csv(spp_floraclean, file = "./outputs/CNCFLORA-Lista-Taxon-vs-RG-ER.csv")

#criando apontador para selecionar dados em spp_floraclean
sel_ptr<-match(dados_ER$NOME_CIENTIFICO,spp_floraclean$`Nome Científico`)

#procurar nomes semelhantes nas duas colunas
#nome_ER<- dados_ER$NOME_CIENTIFICO[9]
#grep(pattern = "Eschweilera",spp_flora$`Nome Científico`,value = TRUE)

dados_ER$status<-spp_floraclean$`Categoria de Risco`[sel_ptr]
#View(dados_ER)

#teste2<-spp_flora$`Categoria de Risco`[teste]
#teste2<-teste2[!is.na(teste2)]
#table(is.na(teste))

# Riqueza por parcela para todas as plaquetas
rich_parc_b10 <- calc_dens(in_tbl=dados_ER, parc="PARCELA", tipo = "NOME_CIENTIFICO")

# Abundância por parcela para todas as plaquetas
ab_parc <- wrap_dens(in_tbl=dados_ER, parc = "PARCELA", tipo = "PLAQUETA", dap = "DAP")

# Abundancia e Riqueza por parcela para plaquetas com DAP abaixo de 10 cm
b10_tbl = dados_ER[which(as.numeric(dados_ER$DAP)<10),]
ab_parc_b10 <- wrap_dens(in_tbl=b10_tbl, parc = "PARCELA", tipo = "PLAQUETA", dap = "DAP")
rich_parc_b10 <- calc_dens(in_tbl=b10_tbl, parc="PARCELA", tipo = "NOME_CIENTIFICO")

# Abundancia e Riqueza por parcela para plaquetas com DAP acima de 10 cm
a10_tbl = dados_ER[which(as.numeric(dados_ER$DAP)>=10),]
ab_parc_a10 <- wrap_dens(in_tbl=a10_tbl, parc = "PARCELA", tipo = "PLAQUETA", dap = "DAP")
rich_parc_a10 <- calc_dens(in_tbl=a10_tbl, parc="PARCELA", tipo = "NOME_CIENTIFICO")

# Abundancia e Riqueza por tratamento
sum_res <- sum_treat(in_tbl=dados_ER)

# Abundancia e Riqueza por tratamento para plaquetas com DAP abaixo de 10 cm
sum_res_b10 <- sum_treat(in_tbl=b10_tbl, rich_per_ha = use_rich_per_ha)
sum_res_b10$table$indice_AB = sum_res_b10$table$Abundância / ab_ref_b10
sum_res_b10$table$indice_RQ = sum_res_b10$table$Riqueza / ifelse(use_rich_per_ha, rich_per_ha_ref_b10, rich_tot_ref_b10)

# Abundancia e Riqueza por tratamento para plaquetas com DAP acima de 10 cm
sum_res_a10 <- sum_treat(in_tbl=a10_tbl, rich_per_ha = use_rich_per_ha)
sum_res_a10$table$indice_AB = sum_res_a10$table$Abundância / ab_ref_a10
sum_res_a10$table$indice_RQ = sum_res_a10$table$Riqueza / ifelse(use_rich_per_ha, rich_per_ha_ref_a10, rich_tot_ref_a10)

# Abundancia e contagem de espécies totais
ab_total = mean(ab_parc, na.rm=T)
ns_total = length(unique(dados_ER$NOME_CIENTIFICO)) -1 # to account for, and remove from result, the "NA" entry
total_df = data.frame("Abundancia_media" = ab_total, "N_ocorrencias" = ns_total)


# Salvando tabelas relevantes
write.csv(sum_res$table, paste0("./outputs/ER_", area_prt, "_ab_rich_total_per_treatment.csv"))
write.csv(sum_res_b10$table, paste0("./outputs/ER_", area_prt, "_ab_rich_DAP_below_10cm_per_treatment.csv"))
write.csv(sum_res_a10$table, paste0("./outputs/ER_", area_prt, "_ab_rich_DAP_above_10cm_per_treatment.csv"))
write.csv(total_df, paste0("./outputs/ER_", area_prt, "_ab_rich_whole_farm.csv"))
