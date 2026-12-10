#libraries
library(tidyverse)
library(sf)
source("functions/agi_calc.R")

land <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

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
all_layers <- st_layers(gdb_path)$name
target_layers <- grep("YRCA", all_layers, value = TRUE, invert = TRUE)

gca_list <- setNames(
  lapply(target_layers, function(lyr) st_read(gdb_path, layer = lyr, quiet = TRUE)),
  target_layers)
gca_layer <- dplyr::bind_rows(gca_list, .id = "source_layer")

ggplot() +
  geom_sf(data = gca_layer, aes(fill = SITE_NAME), alpha = 0.5) +
  geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
  scale_x_continuous(expand =c(0,0),limits = c(-128,-115)) +
  scale_y_continuous(expand=c(0,0),limits = c(30,50)) +
  scale_fill_viridis_d() +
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

ggplot() +
  geom_sf(data = efhca_layer, aes(fill = AREA_NAME), alpha = 0.5) +
  geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
  scale_x_continuous(expand =c(0,0),limits = c(-128,-115)) +
  scale_y_continuous(expand=c(0,0),limits = c(30,50)) +
  scale_fill_viridis_d() +
  theme_minimal() + 
  theme(legend.position = "none")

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
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12))

yrca_agi_avg_yrs <- yrca_agi_avg_dat %>% 
  mutate(year_group = cut(
         year,
         breaks = seq(1993, 2028, by = 5),
         right = FALSE))

ggplot(yrca_agi_avg_yrs, aes(year_group, mean_agi, fill = year_group, color = year_group)) + 
  geom_violin(alpha = 0.3) +
  geom_point(position = "jitter") +
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  xlab("") + 
  ylab("Mean yelloweye rockfish AGI across all YRCAs") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12), 
        legend.position = "none")

yrca_layers <- gca_layers[grepl("YRCA", gca_layers$name), ]

for(layer in 1:nrow(yrca_layers)) {
  curr_yrca = yrca_layers$name[layer]
  curr_layer <- st_read(dsn = gdb_path, layer = curr_yrca)

  yrca_agi <- crop(yelloweye_agi, curr_layer, mask = TRUE)
  yrca_agi_ann <- tapp(yrca_agi, index = "years", fun = mean, na.rm = TRUE)
  yrca_agi_ann_avg <- global(yrca_agi_ann, fun = "mean", na.rm = TRUE)

  if(layer == 1){
    yrca_dat <- data.frame(year = as.numeric(time(yrca_agi_ann)))
    yrca_dat[[curr_yrca]] <- yrca_agi_ann_avg$mean
  } else {
    yrca_dat[[curr_yrca]] <- yrca_agi_ann_avg$mean
  }
}

for(layer in 1:nrow(yrca_layers)) {
  curr_yrca = yrca_layers$name[layer]
  curr_layer <- st_read(dsn = gdb_path, layer = curr_yrca)

  yrca_agi <- crop(yelloweye_agi, curr_layer, mask = TRUE)
  mean_lat <- min(crds(yrca_agi, na.rm = TRUE)[, 2])

  if (layer == 1){
    yrca_vec <- curr_yrca
    lat_vec <- mean_lat
  } else {
    yrca_vec <- c(yrca_vec, curr_yrca)
    lat_vec <- c(lat_vec, mean_lat)
  }
}

lat_df <- data.frame(layer = yrca_vec, mean_lat = lat_vec) %>% arrange(desc(mean_lat))

yrca_dat_long <- yrca_dat %>%
    pivot_longer(
      cols = starts_with("YRCA_"), 
      names_to = "YRCA_closure",           
      values_to = "mean_AGI") 

yrca_dat_long$YRCA_closure <- factor(yrca_dat_long$YRCA_closure, levels = unique(lat_df$layer))

ggplot(yrca_dat_long, aes(YRCA_closure, mean_AGI, fill = YRCA_closure, color = YRCA_closure)) + 
  geom_violin(alpha = 0.3) +
  geom_point(position = "jitter") +
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  xlab("") + 
  ylab("Mean yelloweye rockfish AGI") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12), 
        legend.position = "none", 
        axis.text.x = element_text(angle = 45, hjust = 1))

### trial analysis for GCAs ####
agi_ground_nep <- tpref_oxythresh %>% filter(enviro_layer == "bottom" & rows > 10) %>% filter(survey_1 == "WCANN" | survey_1 == "WCTRI")
gca_noYRCA_layers <- gca_layers[!grepl("YRCA", gca_layers$name), ]
gca_agi_all <- NULL

for(i in 1:nrow(agi_ground_nep)){

  curr_sp <- agi_ground_nep$Common.name[i]
  curr_enviro <- agi_ground_nep$enviro_layer[i]
  curr_sp_agi <- AGI(sp_name = curr_sp, enviro = curr_enviro, take_median = FALSE)

      for(layer in 1:nrow(gca_noYRCA_layers)) {
        curr_gca = gca_noYRCA_layers$name[layer]
        curr_layer <- st_read(dsn = gdb_path, layer = curr_gca) %>% st_transform(crs = 4326)

        gca_agi <- crop(curr_sp_agi, curr_layer, mask = TRUE)
        gca_agi_ann <- tapp(gca_agi, index = "years", fun = mean, na.rm = TRUE)
        gca_agi_ann_avg <- global(gca_agi_ann, fun = "mean", na.rm = TRUE)

        if(layer == 1){
          gca_agi_dat <- data.frame(year = as.numeric(time(yrca_agi_ann)))
          gca_agi_dat$sp_name <- curr_sp
          gca_agi_dat[[curr_gca]] <- gca_agi_ann_avg$mean

        } else {
          gca_agi_dat[[curr_gca]] <- gca_agi_ann_avg$mean
        }
    }
  
  gca_dat_long <- gca_agi_dat %>%
    pivot_longer(
      cols = "GEA_43_Fathom_Spot_20231201":"GEA_Cordell_Bank_20260623", 
      names_to = "GEA_closure",           
      values_to = "mean_AGI") 

  gca_agi_all <- rbind(gca_agi_all, gca_dat_long)
}

for(layer in 1:nrow(gca_noYRCA_layers)) {
  curr_gca = gca_noYRCA_layers$name[layer]
  curr_layer <- st_read(dsn = gdb_path, layer = curr_gca)

  gca_agi <- crop(yelloweye_agi, curr_layer, mask = TRUE)
  mean_lat <- min(crds(gca_agi, na.rm = TRUE)[, 2])

  if (layer == 1){
    gca_vec <- curr_gca
    lat_vec <- mean_lat
  } else {
    gca_vec <- c(gca_vec, curr_gca)
    lat_vec <- c(lat_vec, mean_lat)
  }
}

lat_df <- data.frame(layer = gca_vec, mean_lat = lat_vec) %>% arrange(desc(mean_lat))
gca_agi_all$GEA_closure <- factor(gca_agi_all$GEA_closure, levels = unique(lat_df$layer))

gca_agi_all %>% filter(GEA_closure != "GEA_ALL_20231201") %>%
  ggplot(aes(sp_name, mean_AGI, fill = GEA_closure, color = GEA_closure)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter") +
    scale_fill_viridis_d() +
    scale_color_viridis_d() +
    xlab("") + 
    ylab("Mean AGI") + 
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 14), 
          axis.text = element_text(size = 12), 
          #legend.position = "none", 
          axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(gca_agi_all, aes(GEA_closure, mean_AGI, fill = sp_name, color = sp_name)) + 
  geom_boxplot(alpha = 0.3) +
  #geom_point(position = "jitter") +
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  xlab("") + 
  ylab("Mean AGI") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12), 
        #legend.position = "none", 
        axis.text.x = element_text(angle = 45, hjust = 1))

### trial analysis for EFHCA ####
efhca_agi_all <- NULL
for(i in 1:nrow(agi_ground_nep)){

  curr_sp <- agi_ground_nep$Common.name[i]
  curr_enviro <- agi_ground_nep$enviro_layer[i]
  curr_sp_agi <- AGI(sp_name = curr_sp, enviro = curr_enviro, take_median = FALSE)

      for(layer in 1:nrow(efhca_layer)) {
        curr_layer = efhca_layer[layer,] %>% st_transform(crs = 4326)

          efhca_agi <- tryCatch(
            {crop(curr_sp_agi, curr_layer, mask = TRUE)},
            error = function(e) {
              return(NA)
            }
          )
        
        if(inherits(efhca_agi, "SpatRaster")){
          efhca_agi_ann <- tapp(efhca_agi, index = "years", fun = mean, na.rm = TRUE)
          efhca_agi_ann_avg <- global(efhca_agi_ann, fun = "mean", na.rm = TRUE)

          if(layer == 1){
          efhca_agi_dat <- data.frame(year = as.numeric(time(yrca_agi_ann)))
          efhca_agi_dat$sp_name <- curr_sp
          efhca_agi_dat[[curr_layer$AREA_NAME]] <- efhca_agi_ann_avg$mean
            } else {
          efhca_agi_dat[[curr_layer$AREA_NAME]] <- efhca_agi_ann_avg$mean
            }
        }
      }
  
  efhca_dat_long <- efhca_agi_dat %>%
    pivot_longer(
      cols = "Olympic 2":"Southern CA Bight", 
      names_to = "EFHCA_closure",           
      values_to = "mean_AGI") 

  efhca_agi_all <- rbind(efhca_agi_all, efhca_dat_long)
}

efhca_layer <- efhca_layer %>%
  rowwise() %>%
  mutate(min_lat = st_bbox(geometry)["ymin"]) %>%
  ungroup() %>%
  arrange(desc(min_lat))
  

efhca_agi_all$EFHCA_closure <- factor(efhca_agi_all$EFHCA_closure, levels = unique(efhca_layer$AREA_NAME))

ggplot(efhca_agi_all, aes(EFHCA_closure, mean_AGI, fill = sp_name, color = sp_name)) + 
  geom_boxplot(alpha = 0.3) +
  #geom_point(position = "jitter") +
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  xlab("") + 
  ylab("Mean AGI") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12), 
        #legend.position = "none", 
        axis.text.x = element_text(angle = 45, hjust = 1))

### trial analysis for MPAs ####
mpa_layer <- rbind(mpa_fed_layer, mpa_state_layer)

mpa_agi_all <- NULL
for(i in 1:nrow(agi_ground_nep)){

  curr_sp <- agi_ground_nep$Common.name[i]
  curr_enviro <- agi_ground_nep$enviro_layer[i]
  curr_sp_agi <- AGI(sp_name = curr_sp, enviro = curr_enviro, take_median = FALSE)

      for(layer in 1:nrow(mpa_layer)) {
        curr_layer = mpa_layer[layer,] %>% st_transform(crs = 4326)

          mpa_agi <- tryCatch(
            {crop(curr_sp_agi, curr_layer, mask = TRUE)},
            error = function(e) {
              return(NA)
            }
          )
        
        if(inherits(mpa_agi, "SpatRaster")){
          mpa_agi_ann <- tapp(mpa_agi, index = "years", fun = mean, na.rm = TRUE)
          mpa_agi_ann_avg <- global(mpa_agi_ann, fun = "mean", na.rm = TRUE)

          if(layer == 1){
            mpa_agi_dat <- data.frame(year = as.numeric(time(yrca_agi_ann)))
            mpa_agi_dat$sp_name <- curr_sp
            mpa_agi_dat[[curr_layer$Site_Name]] <- mpa_agi_ann_avg$mean
              } else {
            mpa_agi_dat[[curr_layer$Site_Name]] <- mpa_agi_ann_avg$mean
          }
        }
      }
  
  mpa_dat_long <- mpa_agi_dat %>%
    pivot_longer(
      cols = 3:210,
      names_to = "MPA_closure",           
      values_to = "mean_AGI") 

  mpa_agi_all <- rbind(mpa_agi_all, mpa_dat_long)
}

mpa_layer <- mpa_layer %>%
  st_transform(crs = 4326) %>%
  rowwise() %>%
  mutate(min_lat = st_bbox(geometry)["ymin"]) %>%
  ungroup() %>%
  arrange(desc(min_lat))

mpa_agi_all$MPA_closure <- factor(mpa_agi_all$MPA_closure, levels = unique(mpa_layer$Site_Name))

ggplot(drop_na(mpa_agi_all), aes(MPA_closure, mean_AGI, fill = sp_name, color = sp_name)) + 
  geom_boxplot(alpha = 0.3) +
  #geom_point(position = "jitter") +
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  xlab("") + 
  ylab("Mean AGI") + 
  tidyquant::theme_tq() + 
  theme(axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12), 
        #legend.position = "none", 
        axis.text.x = element_text(angle = 45, hjust = 1))
