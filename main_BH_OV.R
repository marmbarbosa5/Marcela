library(readxl)
library(readr)

source("./scripts/calc_dens.R")
source("./scripts/wrap_dens.R")
source("./scripts/sum_treat.R")
source("./scripts/params_MA.R")

# Controla qual planilha usar (a da área restaurada ou a da área de veg. nativa)
#use_rest = T

# Controla qual fazenda usar
#use_BH = F

base_name = ifelse(use_BH,
                   "./inputs/BH_OV/LOAD_RESULTADOS_BH_",
                   "./inputs/BH_OV/LOAD_RESULTADOS_OV_")

name_prt = ifelse(use_BH, "BH", "OV")

area_vals = c(0.01, 0.09, 0.25)
if(!(use_rest) & !(use_BH)) area_vals = c(0.04, 0.25, 0.5) # apenas para veg. nat. da OV

if (use_rest){area_prt = "rest"; input_sufix = "restauracao"
} else {area_prt = "natveg"; input_sufix = "veg_nativa_harmonized"}

#carregando dados da restauracao 
#dados_farm = dados de monitoramento da restauracao Entre Rios
dados_farm <- as.data.frame(read_excel(paste0(base_name, input_sufix, ".xlsx"), sheet = "LEV_FUSTES_25"))
#summary(dados_farm$scientificNameID)
#summary(dados_farm$PLAQUETA)

# removendo dados com DAP abaixo de 4.7 cm para ficar conforme com refs. em params_MA
dados_farm = dados_farm[dados_farm$DAP>4.7,]

#carregando informação das spp do CNFlora
spp_flora <- read_csv("./inputs/CNCFLORA-Lista-Taxon-65313e8c-6e27-4440-b138-00bc0e3255b2.csv")

#criando um subset do spp flora apenas com linhas que estão em dados_farm
spp_floraclean<-spp_flora[which(spp_flora$`Nome Científico` %in% dados_farm$NOME_CIENTIFICO ),]
write.csv(spp_floraclean, file = paste0("./outputs/CNCFLORA-Lista-Taxon-vs-RG-", name_prt,".csv"))

#criando apontador para selecionar dados em spp_floraclean
sel_ptr<-match(dados_farm$NOME_CIENTIFICO,spp_floraclean$`Nome Científico`)

#procurar nomes semelhantes nas duas colunas
#nome_ER<- dados_farm$NOME_CIENTIFICO[9]
#grep(pattern = "Eschweilera",spp_flora$`Nome Científico`,value = TRUE)

dados_farm$status<-spp_floraclean$`Categoria de Risco`[sel_ptr]
#View(dados_farm)

#teste2<-spp_flora$`Categoria de Risco`[teste]
#teste2<-teste2[!is.na(teste2)]
#table(is.na(teste))

# Riqueza por parcela para todas as plaquetas
rich_parc <- calc_dens(in_tbl=dados_farm, parc="PARCELA", tipo = "NOME_CIENTIFICO")

# Abundância por parcela para todas as plaquetas
ab_parc <- wrap_dens(in_tbl=dados_farm, parc = "PARCELA", tipo = "PLAQUETA", dap = "DAP", areas = area_vals)

# Abundancia e Riqueza por tratamento individual
sum_res <- sum_treat(in_tbl=dados_farm)
sum_res$table$indice_AB = sum_res$table$Abundância / ab_ref
sum_res$table$indice_RQ = sum_res$table$Riqueza / rich_ref

# Abundancia e Riqueza por tratamento generico
dados_gen = dados_farm
dados_gen[dados_gen$TÉCNICA %in% c("MRNdro_sementes", "MRNdro_mudas", "MRNmecIN", "MRNdro_sem_intervencao",
                                   "MRNdro", "MRNdroCR"), "TÉCNICA"] = "MRN"
dados_gen[dados_gen$TÉCNICA %in% c("BRNY_100", "BRNYC", "BRNY_C", "BRNY_CCR"), "TÉCNICA"] = "BRN"
gen_res <- sum_treat(in_tbl=dados_gen)
gen_res$table$indice_AB = gen_res$table$Abundância / ab_ref
gen_res$table$indice_RQ = gen_res$table$Riqueza / rich_ref

# Fundindo tabelas resultantes
tbl_res = rbind(sum_res$table, gen_res$table)

# Abundancia e contagem de espécies totais
ab_total = mean(ab_parc, na.rm=T)
ns_total = length(unique(dados_farm$NOME_CIENTIFICO)) -1 # to account for, and remove from result, the "NA" entry
total_df = data.frame("Abundancia_media" = ab_total, "N_ocorrencias" = ns_total)

# Salvando tabelas relevantes
write.csv(tbl_res, paste0("./outputs/", name_prt, "_", area_prt, "_ab_rich_total_per_treatment.csv"))
write.csv(total_df, paste0("./outputs/", name_prt, "_", area_prt, "_ab_rich_whole_farm.csv"))
