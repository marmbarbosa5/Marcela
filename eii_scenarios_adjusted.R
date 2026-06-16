library(terra)
library(sf)

# Preparing inputs 
biomes<-read_sf("/dados/bd_iis/Biomas_shapes_MMA/biomas_ibge_2019/lm_bioma_250.shp")

names_biomes<-biomes$Bioma

ma<-biomes[biomes$Bioma == "Mata Atlântica", ]
amz<-biomes[biomes$Bioma == "Amazônia", ]

feas_area_pes<-rast("/dados/projetos_andamento/mini-bezos/feasible_area_ha_pes.tif")
feas_area_opt<-rast("/dados/projetos_andamento/mini-bezos/feasible_area_ha_opt.tif")
feas_area_cur<-rast("/dados/projetos_andamento/mini-bezos/feasible_area_ha_cur.tif")
feas_area_cen<-rast("/dados/projetos_andamento/mini-bezos/feasible_area_ha_cen.tif")

# Definir projecao 
alb<- "+proj=aea +lat_0=-32 +lon_0=-60 +lat_1=-5 +lat_2=-42 +x_0=0 +y_0=0 +ellps=aust_SA +units=m +no_defs"

ma_alb<-st_transform(ma, alb)
amz_alb<-st_transform(amz,alb)

# Padronizar cenários para albers: 
feas_area_pes_reprj<-project(feas_area_pes, alb, method="bilinear")
feas_area_opt_reprj<-project(feas_area_opt, alb, method="bilinear")
feas_area_cur_reprj<-project(feas_area_cur, alb, method="bilinear")
feas_area_cen_reprj<-project(feas_area_cen, alb, method="bilinear")

# Cortar os cenários

## AMAZONIA

feas_area_pes_reprj_amz<-crop(mask(feas_area_pes_reprj, amz_alb), amz_alb)
feas_area_opt_reprj_amz<-crop(mask(feas_area_opt_reprj, amz_alb), amz_alb)
feas_area_cur_reprj_amz<-crop(mask(feas_area_cur_reprj, amz_alb), amz_alb)
feas_area_cen_reprj_amz<-crop(mask(feas_area_cen_reprj, amz_alb), amz_alb)

## MATA ATLANTICA

feas_area_pes_reprj_ma<-crop(mask(feas_area_pes_reprj, ma_alb), ma_alb)
feas_area_opt_reprj_ma<-crop(mask(feas_area_opt_reprj, ma_alb), ma_alb)
feas_area_cur_reprj_ma<-crop(mask(feas_area_cur_reprj, ma_alb), ma_alb)
feas_area_cen_reprj_ma<-crop(mask(feas_area_cen_reprj, ma_alb), ma_alb)

# Exportar os rasters

## Amazonia

writeRaster(
  feas_area_pes_reprj_amz,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_pes_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_opt_reprj_amz,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_opt_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_cur_reprj_amz,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_cur_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_cen_reprj_amz,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_cen_reprj_amz.tif",
  overwrite = TRUE
)

#Mata Atlântica

writeRaster(
  feas_area_pes_reprj_ma,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_pes_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_opt_reprj_ma,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_opt_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_cur_reprj_ma,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_cur_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  feas_area_cen_reprj_ma,
  "/dados/projetos_andamento/mini-bezos/out/feas_area_ha_cen_reprj_ma.tif",
  overwrite = TRUE
)


# Preparing inputs

## EII

eii_amz_hfi_discounted <- rast("/dados/projetos_andamento/mini-bezos/eii_amz_hfi_discounted.tif")
eii_ma_hfi_discounted <- rast("/dados/projetos_andamento/mini-bezos/eii_ma_hfi_discounted.tif")

## Scenarios

### Amazonia

feas_area_ha_cur_reprj_amz <- rast("/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_ha_cur_reprj_amz.tif")
feas_area_ha_cen_reprj_amz <- rast("/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_ha_cen_reprj_amz.tif")
feas_area_ha_opt_reprj_amz <- rast("/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_ha_opt_reprj_amz.tif")
feas_area_ha_pes_reprj_amz <- rast("/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_ha_pes_reprj_amz.tif")

### Mata Atlantica

feas_area_ha_cur_reprj_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_ha_cur_reprj_ma.tif")
feas_area_ha_cen_reprj_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_ha_cen_reprj_ma.tif")
feas_area_ha_opt_reprj_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_ha_opt_reprj_ma.tif")
feas_area_ha_pes_reprj_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_ha_pes_reprj_ma.tif")

# Verify projections and resolutions

same.crs(eii_amz_hfi_discounted, feas_area_ha_cur_reprj_amz)
res(eii_amz_hfi_discounted)
res(feas_area_ha_cur_reprj_amz)

# Resample scenarios to a 1km2 resolution by using eii as raster reference

## Function to resample raster to a target resolution

resample_to_resolution <- function(raster_input,
                                   template,
                                   method = "bilinear") {
  # Create template raster
  #template <- rast(
  #  ext = ext(raster_input),
  #  crs = crs(raster_input),
  #  resolution = c(target_res, target_res)
  #)
  
  raster_resampled <- resample(raster_input, template, method = method)
  return(raster_resampled)
}

# Apply resampling

rasters_list <- list(
  feas_cur_amz = feas_area_ha_cur_reprj_amz,
  feas_cen_amz = feas_area_ha_cen_reprj_amz,
  feas_opt_amz = feas_area_ha_opt_reprj_amz,
  feas_pes_amz = feas_area_ha_pes_reprj_amz,
  feas_cur_ma = feas_area_ha_cur_reprj_ma,
  feas_cen_ma = feas_area_ha_cen_reprj_ma,
  feas_opt_ma = feas_area_ha_opt_reprj_ma,
  feas_pes_ma = feas_area_ha_pes_reprj_ma
)

rasters_1km_amz <- lapply(
  rasters_list[1:4],
  resample_to_resolution,
  template=eii_amz_hfi_discounted,
  method = "bilinear"
)

rasters_1km_ma <- lapply(
  rasters_list[5:8],
  resample_to_resolution,
  template=eii_ma_hfi_discounted,
  method = "bilinear"
)

# Export rasters (ha unit)

## Amazonia

writeRaster(
    rasters_1km_amz[["feas_cur_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_res1km_ha_cur_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz[["feas_cen_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_res1km_ha_cen_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz[["feas_opt_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_res1km_ha_opt_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz[["feas_pes_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/ha/feas_area_res1km_ha_pes_reprj_amz.tif",
  overwrite = TRUE
)

## Mata Atlantica

writeRaster(
  rasters_1km_ma[["feas_cur_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_res1km_ha_cur_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma[["feas_cen_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_res1km_ha_cen_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma[["feas_opt_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_res1km_ha_opt_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma[["feas_pes_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/ha/feas_area_res1km_ha_pes_reprj_ma.tif",
  overwrite = TRUE
)

# Convert unit from ha to km² and export

# Amazônia
rasters_1km_amz_km2 <- lapply(
  rasters_1km_amz,
  function(x) x / 100
)


writeRaster(
  rasters_1km_amz_km2[["feas_cur_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cur_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz_km2[["feas_cen_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cen_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz_km2[["feas_opt_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_opt_reprj_amz.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_amz_km2[["feas_pes_amz"]],
  "/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_pes_reprj_amz.tif",
  overwrite = TRUE
)


# Mata Atlântica
rasters_1km_ma_km2 <- lapply(
  rasters_1km_ma,
  function(x) x / 100
)

writeRaster(
  rasters_1km_ma_km2[["feas_cur_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cur_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma_km2[["feas_cen_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cen_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma_km2[["feas_opt_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_opt_reprj_ma.tif",
  overwrite = TRUE
)

writeRaster(
  rasters_1km_ma_km2[["feas_pes_ma"]],
  "/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_pes_reprj_ma.tif",
  overwrite = TRUE
)

#----- Multiplicação dos cenários x EII -------#

#amz - amazônia
eii_amz <- rast("/dados/projetos_andamento/mini-bezos/eii_amz_hfi_discounted.tif")

cur_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cur_reprj_amz.tif")
cur_amz_bin <- cur_amz > 0
freq(cur_amz_bin)

opt_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_opt_reprj_amz.tif")
opt_amz_bin <- opt_amz > 0
freq(opt_amz_bin)

pes_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_pes_reprj_amz.tif")
pes_amz_bin <- pes_amz > 0
freq(pes_amz_bin)

cen_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cen_reprj_amz.tif")
cen_amz_bin <- cen_amz > 0
freq(cen_amz_bin)

compareGeom(eii_amz, cur_amz_bin)
compareGeom(eii_amz, pes_amz_bin)
compareGeom(eii_amz, cen_amz_bin)
compareGeom(eii_amz, opt_amz_bin)

priority_cur_amz <- cur_amz_bin * eii_amz
priority_pes_amz <- pes_amz_bin * eii_amz
priority_cen_amz <- cen_amz_bin * eii_amz
priority_opt_amz <- opt_amz_bin * eii_amz

plot(priority_cur_amz)
plot(priority_pes_amz)
plot(priority_cen_amz)
plot(priority_opt_amz)

writeRaster(
  priority_opt_amz,
  "outputs_priority/priority_opt_amz.tif",
  overwrite = TRUE
)

writeRaster(
  priority_pes_amz,
  "outputs_priority/priority_pes_amz.tif",
  overwrite = TRUE
)

writeRaster(
  priority_cen_amz,
  "outputs_priority/priority_cen_amz.tif",
  overwrite = TRUE
)

writeRaster(
  priority_cur_amz,
  "outputs_priority/priority_cur_amz.tif",
  overwrite = TRUE
)


# EIIscore = soma dos pEII dentro de cada pixel, por cenário #

pEII_cur_amz<-global(priority_cur_amz,
       "sum",
       na.rm = TRUE)

pEII_pes_amz<-global(priority_pes_amz,
                     "sum",
                     na.rm = TRUE)

pEII_cen_amz<-global(priority_cen_amz,
                     "sum",
                     na.rm = TRUE)

pEII_opt_amz<-global(priority_opt_amz,
                     "sum",
                     na.rm = TRUE)
pEII_cur_amz
pEII_pes_amz
pEII_cen_amz
pEII_opt_amz


#ma - mata atlântica

eii_ma<- rast("/dados/projetos_andamento/mini-bezos/eii_ma_hfi_discounted.tif")

cur_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cur_reprj_ma.tif")
cur_ma_bin <- cur_ma > 0
freq(cur_ma_bin)

pes_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_pes_reprj_ma.tif")
pes_ma_bin <- pes_ma > 0
freq(pes_ma_bin)

cen_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cen_reprj_ma.tif")
cen_ma_bin <- cen_ma > 0
freq(cen_ma_bin)

opt_ma <- rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_opt_reprj_ma.tif")
opt_ma_bin <- opt_ma > 0
freq(opt_ma_bin)

compareGeom(eii_ma, cur_ma_bin)
compareGeom(eii_ma, pes_ma_bin)
compareGeom(eii_ma, cen_ma_bin)
compareGeom(eii_ma, opt_ma_bin)

priority_cur_ma <- cur_ma_bin * eii_ma
priority_pes_ma <- pes_ma_bin * eii_ma
priority_cen_ma <- cen_ma_bin * eii_ma
priority_opt_ma <- opt_ma_bin * eii_ma

plot(priority_cur_ma)
plot(priority_pes_ma)
plot(priority_cen_ma)
plot(priority_opt_ma)

writeRaster(
  priority_cur_ma,
  "outputs_priority/priority_cur_ma.tif",
  overwrite = TRUE
)

writeRaster(
  priority_pes_ma,
  "outputs_priority/priority_pes_ma.tif",
  overwrite = TRUE
)

writeRaster(
  priority_cen_ma,
  "outputs_priority/priority_cen_ma.tif",
  overwrite = TRUE
)

writeRaster(
  priority_opt_ma,
  "outputs_priority/priority_opt_ma.tif",
  overwrite = TRUE
)



# EIIscore = soma dos pEII dentro de cada pixel, por cenário. Melhor considerar como Restoration Priority Score#

pEII_cur_ma<-global(priority_cur_ma,
                     "sum",
                     na.rm = TRUE)

pEII_pes_ma<-global(priority_pes_ma,
                     "sum",
                     na.rm = TRUE)

pEII_cen_ma<-global(priority_cen_ma,
                     "sum",
                     na.rm = TRUE)

pEII_opt_ma<-global(priority_opt_ma,
                     "sum",
                     na.rm = TRUE)


pEII_cur_ma
pEII_pes_ma
pEII_cen_ma
pEII_opt_ma 


((pEII_pes_ma - pEII_cur_ma)/pEII_cur_ma)*100
((pEII_cen_ma - pEII_cur_ma)/pEII_cur_ma)*100
((pEII_opt_ma - pEII_cur_ma)/pEII_cur_ma)*100


#------------------Benefícios das Variáveis nos Cenários------------------#
#CARBONO AMZ
carbon<- rast("c_1km_tonkm.tif")
forest_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/forest_amz_1km_2024mapbio.tif")

base_carbon_amz<- (carbon * forest_amz)
base_carbon_amz[base_carbon_amz<0]<-0

ben_base_carbon_amz<-sum(values(base_carbon_amz),
                        na.rm=TRUE)

plot(base_carbon_amz)


opt_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_opt_reprj_amz.tif")
cen_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cen_reprj_amz.tif")
pes_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_pes_reprj_amz.tif")
cur_amz<-rast("/dados/projetos_andamento/mini-bezos/out/amz/km2/feas_area_res1km_km2_cur_reprj_amz.tif")

carb_opt_amz<-(opt_amz * carbon)
carb_cen_amz<-(cen_amz * carbon)
carb_pes_amz<-(pes_amz * carbon)
carb_cur_amz<-(cur_amz * carbon)

# ----------  Agregar cenários ao baseline -------#

carb_opt_amz<-(carb_opt_amz + base_carbon_amz)
carb_cen_amz<-(carb_cen_amz + base_carbon_amz)
carb_pes_amz<-(carb_pes_amz + base_carbon_amz)
carb_cur_amz<-(carb_cur_amz + base_carbon_amz)


ben_carb_opt_amz<-sum(values(carb_opt_amz),
                     na.rm=TRUE)
ben_carb_cen_amz<-sum(values(carb_cen_amz),
                     na.rm=TRUE)
ben_carb_pes_amz<-sum(values(carb_pes_amz),
                     na.rm=TRUE)
ben_carb_cur_amz<-sum(values(carb_cur_amz),
                     na.rm=TRUE)

((ben_carb_opt_amz - ben_base_carbon_amz)/ben_base_carbon_amz) * 100
((ben_carb_pes_amz - ben_base_carbon_amz)/ben_base_carbon_amz) * 100
((ben_carb_cen_amz - ben_base_carbon_amz)/ben_base_carbon_amz) * 100
((ben_carb_cur_amz - ben_base_carbon_amz)/ben_base_carbon_amz) * 100




#-------------------------CARBONO MA ---------------------------------------#

carbon<- rast("c_1km_tonkm.tif")

forest_ma<-rast("/dados/projetos_andamento/mini-bezos/forest_ma_1km_2024mapbio.tif")
base_carbon_ma<- (carbon * forest_ma)

plot(base_carbon_ma)

base_carbon_ma[base_carbon_ma<0]<-0
ben_base_carbon_ma<-sum(values(base_carbon_ma),
                        na.rm=TRUE)

opt_ma<-rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_opt_reprj_ma.tif")
cen_ma<-rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cen_reprj_ma.tif")
pes_ma<-rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_pes_reprj_ma.tif")
cur_ma<-rast("/dados/projetos_andamento/mini-bezos/out/ma/km2/feas_area_res1km_km2_cur_reprj_ma.tif")

carb_opt_ma<-(opt_ma * carbon)
carb_cen_ma<-(cen_ma * carbon)
carb_pes_ma<-(pes_ma * carbon)
carb_cur_ma<-(cur_ma * carbon)

# ----------  Agregar cenários ao baseline -------#

carb_opt_ma<-(carb_opt_ma + base_carbon_ma)
carb_cen_ma<-(carb_cen_ma + base_carbon_ma)
carb_pes_ma<-(carb_pes_ma + base_carbon_ma)
carb_cur_ma<-(carb_cur_ma + base_carbon_ma)


ben_carb_opt_ma<-sum(values(carb_opt_ma),
                     na.rm=TRUE)
ben_carb_cen_ma<-sum(values(carb_cen_ma),
                     na.rm=TRUE)
ben_carb_pes_ma<-sum(values(carb_pes_ma),
                   na.rm=TRUE)
ben_carb_cur_ma<-sum(values(carb_cur_ma),
                     na.rm=TRUE)


((ben_carb_opt_ma - ben_base_carbon_ma)/ben_base_carbon_ma) * 100
((ben_carb_pes_ma - ben_base_carbon_ma)/ben_base_carbon_ma) * 100
((ben_carb_cen_ma - ben_base_carbon_ma)/ben_base_carbon_ma) * 100
((ben_carb_cur_ma - ben_base_carbon_ma)/ben_base_carbon_ma) * 100
