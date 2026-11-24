#libraries
library(tidyverse)
library(sf)

gdb_path <- "data/enviro/nep/WCR_GCA.gdb"

# View all layers, geometry types, and feature counts
gca_layers <- st_layers(gdb_path)

# key species: yelloweye rockfish - filter for YRCA_ALL. seem to all be constant area closures
# ignore cowcod conservation areas since not included species
# GEAs protect sensitive areas year round and closed to both comm and rec groundfish fisheries -- just grab GEA_ALL
# trawl/nontrawl RCAs are specific to gear type and cover all rockfish species. Trawl RCA (limited entry and open access non-groundfish trawl gears); non-trawl (limited entry non-trawl and open access non-trawl gears)
# does not include recreational rockfish conservation areas. Also doesn't include bloack area closures or bycatch reduction areas, though these pertain to species not being evaluted here (salmon and whiting, respectively)
my_layer <- st_read(dsn = gdb_path, layer = "GEA_ALL_20231201")


ggplot(data = my_layer) +
  geom_sf() +
  theme_minimal()

