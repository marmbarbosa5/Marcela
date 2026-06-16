#in_tbl=dados_ER; parc= "PARCELA"; plac= "PLAQUETA"
calc_dens = function(in_tbl, parc="PARCELA", tipo="PLAQUETA", area_parc_ha = 50){
  if (nrow(in_tbl) == 0) return(NA)
  in_tbl = as.data.frame(in_tbl)
  in_tbl = in_tbl[!is.na(in_tbl[,tipo]),]
  in_tbl = in_tbl[!grepl(pattern = "NA", in_tbl[,tipo]),]
  parcs=unique(in_tbl[,parc])
  res<-c()
  for(parc_ID in parcs){ #parc_ID=parcs[[6]]
    ID_ptr<-in_tbl[,parc]==parc_ID  
    res<-c(res, length(unique(in_tbl[ID_ptr,tipo]))/area_parc_ha )
  } #final do for de parcelas
  names(res)=parcs
  return(res)
} #final da função
