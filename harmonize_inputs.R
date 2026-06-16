rm(list=ls())
library(readxl)

# BH/OV rest. ------------------------------------------------------------------
input_tbl = as.data.frame(read_excel("/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_OV_BH_restauracao.xlsx", sheet = "LEV_FUSTES_25"))

dados_OV = input_tbl[input_tbl$PROPRIEDADE == "OV",]
dados_BH = input_tbl[input_tbl$PROPRIEDADE == "BH",]

write_xlsx(list("LEV_FUSTES_25" = dados_OV),
          "/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_OV_restauracao.xlsx")

write_xlsx(list("LEV_FUSTES_25" = dados_BH),
          "/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_BH_restauracao.xlsx")


# BH nat. veg. -----------------------------------------------------------------
BH_natveg = as.data.frame(read_excel("/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_BH_veg_nativa.xlsx", sheet = "LEV_FUSTES"))

write_xlsx(list("LEV_FUSTES_25" = BH_natveg),
           "/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_BH_veg_nativa_harmonized.xlsx")


# OV nat. veg. -----------------------------------------------------------------
OV_natveg = as.data.frame(read_excel("/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_OV_veg_nativa.xlsx", sheet = "GERAL_SF"))

names(OV_natveg)[names(OV_natveg) == "DAP_cm"] = "DAP"
names(OV_natveg)[names(OV_natveg) == "N_CIENTIICO"] = "NOME_CIENTIFICO"
names(OV_natveg)[names(OV_natveg) == "METODOLOGIA"] = "TÉCNICA"

write_xlsx(list("LEV_FUSTES_25" = OV_natveg),
           "/dados/projetos_andamento/re.green/QH/input/BH_OV/LOAD_RESULTADOS_OV_veg_nativa_harmonized.xlsx")
