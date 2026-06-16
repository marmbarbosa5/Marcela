#in_tbl=dados_ER; parc= "PARCELA"; tipo= "PLAQUETA"; dap="DAP"

wrap_dens = function(in_tbl, parc = "PARCELA", tipo = "PLAQUETA", dap = "DAP",
                     delims = c(0, 5, 10), areas = c(0.01, 0.09, 0.25)){
  dap_vals = as.numeric(in_tbl[,dap])
  delims = c(delims,Inf)
  table_list = list()
  # dividir em table_list as classes diamétricas 
  for (d in 1:(length(delims)-1)) { 
    d_ptr <- (dap_vals>=delims[d]) & (dap_vals<delims[d+1])
    table_list[[length(table_list)+1]] = in_tbl[which(d_ptr),] 
  }
  
  # lista de contagens de tipos unicos em parcs unicas
  n_list = lapply(table_list, calc_dens, area_parc_ha = 1) # we are using calc_dens to get the counts, not the densities, thus area_parc_ha must be set to 1
  
  # contagens corrigidas pelas areas
  n_corr = lapply(1:length(n_list), function(x) n_list[[x]] * areas[length(areas)]/areas[x])
  
  # Abundancias
  ab = c()
  for (parc_id in unique(in_tbl[,parc])){
    #parc_id = unique(in_tbl[,parc])[[4]]
    
    # A* = ((N_1 * (S_3 / S_1)) + (N_2 * (S_3 / S_2)) + N_3 * (S_3 / S_3)) / S_3
    ab = c(ab, sum(as.numeric(sapply(n_corr, function(x) x[names(x) %in% parc_id])), na.rm=T) / areas[length(areas)])
    names(ab)[length(ab)] = parc_id
  }
  
  return(ab)
  
} # final da função



# Detalhamento da estimativa de Abundância -------------------------------------

# _1: 1 cm < dap < 5 cm
# _2: 5 cm < dap < 10 cm
# _3: dap > 10 cm

# S_1 = 100 m2
# S_2 = 900 m2
# S_3 = 2500 m2

# Abundancia (A) = Contagem de ind. (N) / Área (S)
# Riqueza (R) = Contagem de spp. (N) / Área (S)

# A_1 = N_1 / S_1
# A_2 = N_2 / S_2
# A_3 = N_3 / S_3

# A* = N* / S_3 = (N*_1 + N*_2 + N_3) / S_3

# Assumindo que A*_1 = A_1 => N*_1 / S_3 = N_1 / S_1 => N*_1 = N_1 * (S_3 / S_1)

# Da mesma forma A*_2 = A_2 => N*_2 / S_3 = N_2 / S_2 => N*_2 = N_2 * (S_3 / S_2)

# Finalmente: A* = ((N_1 * (S_3 / S_1)) + (N_2 * (S_3 / S_2)) + N_3) / S_3
