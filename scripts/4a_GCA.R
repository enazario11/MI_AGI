#libraries
library(tidyverse)
library(sf)
source("functions/agi_calc.R")

### management area shapefiles ####
#West Coast EEZ
eez_layer <- read_sf("data/enviro/nep/eez/eez.shp")
eez_west <-  st_crop(eez_layer, xmin = -130, xmax = -110, ymin = 30, ymax = 50)

ggplot(data = eez_west) +
  geom_sf() +
  theme_minimal()

#MPA layers
mpa_fed_layer <- st_read("data/enviro/nep/WC_MPA/data/commondata/mpa_selections_noaa/MPA_Fed_noEFH.shp") %>% filter(!grepl("Essential Fish Habitat", Site_Name))

ggplot(data = mpa_fed_layer) +
  geom_sf() +
  theme_minimal()

mpa_state_layer <- st_read("data/enviro/nep/WC_MPA/data/commondata/mpa_selections_noaa/MPA_State.shp")

ggplot(data = mpa_state_layer) +
  geom_sf() +
  theme_minimal()

#groundfish conservation areas
gdb_path <- "data/enviro/nep/WCR_GCA.gdb"

  # View all layers, geometry types, and feature counts
  gca_layers <- st_layers(gdb_path)

# key species: yelloweye rockfish - filter for YRCA_ALL. seem to all be constant area closures
# ignore cowcod conservation areas since not included species
# Groundfish exclusion areas (GEAs) protect sensitive areas year round and closed to both comm and rec groundfish fisheries -- just grab GEA_ALL
# trawl/nontrawl RCAs are specific to gear type and cover all rockfish species. Trawl RCA (limited entry and open access non-groundfish trawl gears); non-trawl (limited entry non-trawl and open access non-trawl gears)
# does not include recreational rockfish conservation areas. Also doesn't include bloack area closures or bycatch reduction areas, though these either pertain to species not being evaluted here or are highly temporary closures so static maps are likely inaccurate (salmon and whiting, respectively)
gca_layer <- st_read(dsn = gdb_path, layer = "YRCA_All_20231201")

ggplot(data = gca_layer) +
  geom_sf() +
  theme_minimal()

#Essential fish habitat conservation areas (EFHCA). Area created and enforced to protect groundfish essential fish habitat. Number of fishing limitations in these zones. 
# 700 fm (1280 m) contour 
efhca_layer_700 <- read_sf("data/enviro/nep/EFHCA shapefile_2020/EFH_700fm_polygons_v20191107.shp")

ggplot(data = efhca_layer_700) +
  geom_sf() +
  theme_minimal()

efhca_layer <- read_sf("data/enviro/nep/EFHCA shapefile_2020/EFH_ConsArea_polygons_v20191107.shp")

ggplot(data = efhca_layer) +
  geom_sf() +
  theme_minimal()

# Essential fish habitat deep-sea ecosystem conservation area (DECA) -- active > 3500m depth. Closed to bottom contact gear to protect deep-water habitats including deep-sea corals. Number of fishing prohibitions. 
deca_layer <- read_sf("data/enviro/nep/DECA_2020/DECA_polygons_v20191107.shp")

ggplot(data = deca_layer) +
  geom_sf() +
  theme_minimal()

### trial analysis for yelloweye rockfish ####
  #load tpref and oxythresh data
sp_dat_tpref <- readRDS(here("data/agi/sp_dat_tpref.rds"))
sp_dat_oxythresh <- readRDS(here("data/agi/sp_dat_oxythresh.rds"))

  #combine to one df
oxytemp <- sp_dat_oxythresh %>% select(c(Common.name, thresh_med, thresh_min, thresh_quant))
tpref_oxythresh <- merge(sp_dat_tpref, oxytemp, by = "Common.name", all = TRUE)
agi_temp <- tpref_oxythresh %>% select(c(Common.name, min_depth, med_depth, quant_depth, Tpref_min, Tpref_med, Tpref_quant, thresh_min, thresh_med, thresh_quant))

  #load fishbase coef data and management zone codes
agi_coef <- read.csv(here("data/agi/agi_coef.csv"))
mgmt_zone <- read.csv(here("data/agi/mgmt_region.csv"))

  #combine fishbase coefs and tpref/oxythresh values
agi_dat <- agi_coef %>% left_join(agi_temp, by = "Common.name")
agi_dat <- agi_dat %>% left_join(mgmt_zone, by = "Common.name")

yelloweye_agi <- AGI(sp_name = "Yelloweye rockfish", enviro = "bottom", take_median = FALSE)

  #get all YRCA polygons
yrca_layer <- st_read(dsn = gdb_path, layer = "YRCA_All_20231201")

ggplot(data = yrca_layer) +
  geom_sf() +
  theme_minimal()

  # extract AGI values for each YRCA boundary
yrca_agi <- crop(yelloweye_agi, yrca_layer, mask = TRUE)
yrca_agi_ann <- tapp(yrca_agi, index = "years", fun = mean, na.rm = TRUE)
yrca_agi_ann_avg <- global(yrca_agi_ann, fun = "mean", na.rm = TRUE)

yrca_agi_avg_dat <- data.frame(year = as.numeric(time(yrca_agi_ann)), 
                               mean_agi = yrca_agi_ann_avg$mean)

ggplot(yrca_agi_avg_dat, aes(year, mean_agi)) +
  geom_point(size = 3, color = "dodgerblue4") +
  geom_line(color = "dodgerblue4", alpha = 0.5) +
  geom_smooth(method = "lm", color = "grey70", se = FALSE, linetype = "dashed") +
  xlab("") + 
  ylab("Mean yelloweye rockfish AGI across all YRCAs") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14))

#plot ideas: violin plot of AGI in each YRCA. Each point is a year. Each violoin is a conservation area, including the ALL layer. Print median above each violin. Could also group by a cluster of 5 years.