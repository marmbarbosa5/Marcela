
sum_treat = function(in_tbl, fun = "mean", rich_per_ha = F,
                     treat = "TÉCNICA", ab_tipo = "PLAQUETA", rich_tipo = "NOME_CIENTIFICO",
                     parc = "PARCELA", dap = "DAP", area_parc_ha = 50,
                     delims = c(0, 5, 10), areas = c(0.01, 0.09, 0.25)){
  
  treat_list = unique(in_tbl[,treat])
  
  res_df = c()
  res_list = list()
  for (i_tr in treat_list){ # i_tr = treat_list[[1]]
    i_tbl = in_tbl[in_tbl[,treat] %in% i_tr,]
    i_ab = wrap_dens(i_tbl, parc, ab_tipo, dap, delims, areas)
    if (rich_per_ha){
      i_rich = calc_dens(i_tbl, parc, rich_tipo)
      prt_rich = do.call(fun, list(i_rich))
    } else {
      i_unique = unique(i_tbl[,rich_tipo])
      i_unique = i_unique[!grepl("NA", i_unique)]
      prt_rich = length(i_unique)
      i_rich = prt_rich
    }
    i_row = data.frame("Tratamento" = i_tr,
                       "Abundância" = do.call(fun, list(i_ab)),
                       "sd_Abundância" = sd(i_ab),
                       "Riqueza" = prt_rich
    )
    res_df = rbind(res_df, i_row)
    res_list[[i_tr]] = list("ab" = i_ab, "rich" = i_rich)
  } # end of loop over treatments
  
  return(list("data" = res_list, "table" = res_df))
}