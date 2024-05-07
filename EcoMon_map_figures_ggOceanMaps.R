###############################################################
###############################################################
#########         EcoMon Map Figures      #####################
###############################################################
## by: Alexandra Cabanelas
###############################################################

## ------------------------------------------ ##
#            Packages -----
## ------------------------------------------ ##
library("colorspace")
library(RColorBrewer)
library(mapdata)
library(ggOceanMaps)
library(ggspatial)
library(sf)
## ------------------------------------------ ##
#            Data -----
## ------------------------------------------ ##
eco_fin <- read.csv(file.path("output",
                              "EcoMon_Plankton_Data_v3_8_georef.csv"))

EMstrat_b <- st_read(file.path("raw", "EcomonStrata_v4b.shp")) #48 polygons 
# v4b created 04JAN2016
st_layers(file.path("raw", "EcomonStrata_v4b.shp"))

#coordinate reference system
st_crs(EMstrat_b)

# CRS WGS 84
EMstrat_b <- st_set_crs(EMstrat_b, 4326)

#coordinate reference system set to WGS84
st_crs(EMstrat_b)

# make an invalid geometry valid
EMstrat_b_valid <- st_make_valid(EMstrat_b)


## ------------------------------------------ ##
#              ggOceanMaps  -----
## ------------------------------------------ ##
#citation("ggOceanMaps")

basemap(limits = c(-80, -62, 32, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  ggspatial::geom_spatial_point(data = eco_fin, 
                                aes(x = lon, y = lat, 
                                    color = Region)) +
  ggspatial::annotation_scale(location = "br") + 
  ggspatial::annotation_north_arrow(location = "br", 
                                    pad_x = unit(0.4, "in"), 
                                    pad_y = unit(0.4, "in"),
                                    which_north = "true",
                                    #style = ggspatial::north_arrow_nautical
  ) 
###############################################################


basemap(limits = c(-80, -64, 32, 46),
        bathymetry = T,
        bathy.style = "rcb") +
  ggspatial::geom_spatial_point(data = eco_fin, 
                                aes(x = lon, y = lat,
                                    color = Region))
###############################################################


basemap(limits = c(-80, -64, 32, 46)) +
  ggspatial::geom_spatial_polygon(data = EMstrat_b, 
                                  aes(fill = Region))
###############################################################


#library("colorspace")
hcl_palettes(plot = TRUE)
qualitative_hcl(4, palette = "Dark 3")
###############################################################

basemap(limits = c(-80, -64, 33, 46),
        #land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  ggspatial::annotation_spatial(data = EMstrat_b, 
                                aes(fill = Region)) +
  ggspatial::annotation_scale(location = "br") + 
  ggspatial::annotation_north_arrow(location = "br", 
                                    pad_x = unit(0.4, "in"), 
                                    pad_y = unit(0.4, "in"),
                                    which_north = "true",
                                    #style = ggspatial::north_arrow_nautical
  ) +
  guides(fill = guide_legend(title = NULL)) +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(size = 15),
        legend.text = element_text(size = 16, color = "black"),
        legend.position = c(0.72,0.32))
###############################################################



basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_b_valid, aes(fill = Region), color = NA) +
  #geom_sf_text(data = EMstrat_b_valid, aes(label = Region), 
  #             size = 4, color = "black") +
  geom_sf_text(data = st_centroid(EMstrat_b_valid), aes(label = Region), 
               size = 4, color = "black") +
  annotation_north_arrow(location = "br", 
                         pad_x = unit(0.4, "in"), 
                         pad_y = unit(0.4, "in"),
                         which_north = "true") +
  guides(fill = guide_legend(title = NULL)) +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 12),
        legend.text = element_text(size = 14))
###############################################################




basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_b_valid, aes(fill = Region), color = NA) +
  #geom_sf_text(data = EMstrat_b_valid, aes(label = Region), 
  #             size = 4, color = "black") +
  #geom_sf_text(data = st_centroid(EMstrat_b_valid), aes(label = Region), 
  #             size = 4, color = "black") +
  ggrepel::geom_label_repel(
    data = EMstrat_b_valid, aes(label = Region, geometry = geometry),
    stat = "sf_coordinates", min.segment.length = 0,
    size = 4, color = "black", box.padding = 0.5) +
  annotation_scale(location = "br") + 
  annotation_north_arrow(location = "br", 
                         pad_x = unit(0.4, "in"), 
                         pad_y = unit(0.4, "in"),
                         which_north = "true") +
  guides(fill = guide_legend(title = NULL)) +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 12),
        legend.text = element_text(size = 14))
###############################################################


centroids <- st_centroid(EMstrat_b_valid)

# Aggregate by Region to get the average centroid
region_centers <- centroids %>%
  st_coordinates() %>%
  as.data.frame() %>%
  dplyr::mutate(Region = EMstrat_b_valid$Region) %>%
  dplyr::group_by(Region) %>%
  dplyr::summarise(lon = mean(X), lat = mean(Y)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = st_crs(EMstrat_b_valid))

# Plot
basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_b_valid, aes(fill = Region), color = NA) +
  geom_sf_text(data = region_centers, aes(label = Region), 
               size = 4, color = "black")
###############################################################

basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_b_valid, aes(fill = Region), color = NA) +
  geom_sf_text(data = region_centers, aes(label = Region), 
               size = 8, fontface = "bold", color = "black") +
  annotation_scale(location = "br") + 
  annotation_north_arrow(location = "br", 
                         pad_x = unit(0.4, "in"), 
                         pad_y = unit(0.4, "in"),
                         which_north = "true") +
  guides(fill = "none") +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(size = 15)) +
  scale_x_continuous(expand = c(0, 0), breaks = seq(-80, -64, by = 4)) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(34, 46, by = 4)) 
###############################################################
EMstrat_sf <- st_as_sf(EMstrat_b_valid)

# Aggregate by region using st_union
EMstrat_b_aggregated <- st_union(EMstrat_sf)
#EMstrat_b_aggregated <- aggregate(EMstrat_b_valid, by = list(Region = EMstrat_b_valid$Region), FUN = function(x) st_union(x))

basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_b_aggregated, aes(fill = NULL), color = "black") + # Set fill to NULL
  geom_sf_text(data = region_centers, aes(label = Region), 
               size = 8, fontface = "bold", color = "black") + 
  annotation_scale(location = "br") + 
  annotation_north_arrow(location = "br", 
                         pad_x = unit(0.4, "in"), 
                         pad_y = unit(0.4, "in"),
                         which_north = "true") +
  guides(fill = "none") +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(size = 15)) +
  scale_x_continuous(expand = c(0, 0), breaks = seq(-80, -64, by = 4)) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(34, 46, by = 4))




EMstrat_sf <- st_as_sf(EMstrat_b_valid)

# Aggregate by region using st_union
EMstrat_b_aggregated <- st_union(EMstrat_sf)

basemap(limits = c(-80, -64, 33, 46),
        land.col = "gray21",
        land.border.col = NA,
        grid.col = NA) +
  geom_sf(data = EMstrat_sf, aes(fill = NULL), color = "black") + # Plot original polygons
  geom_sf(data = EMstrat_b_aggregated, aes(fill = NULL), color = "black") + # Plot aggregated polygons
  geom_sf_text(data = region_centers, aes(label = Region), 
               size = 8, fontface = "bold", color = "black") + 
  annotation_scale(location = "br") + 
  annotation_north_arrow(location = "br", 
                         pad_x = unit(0.4, "in"), 
                         pad_y = unit(0.4, "in"),
                         which_north = "true") +
  guides(fill = "none") +
  scale_fill_manual(values = c("GB" = "#E16A86", 
                               "GOM" = "#909800", 
                               "MAB" = "#00AD9A", 
                               "SNE" = "#9183E6"),
                    labels = c("GB" = "Georges Bank", 
                               "GOM" = "Gulf of Maine", 
                               "MAB" = "Mid-Atlantic Bight", 
                               "SNE" = "Southern New England")) +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(size = 15)) +
  scale_x_continuous(expand = c(0, 0), breaks = seq(-80, -64, by = 4)) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(34, 46, by = 4))



#https://download.gebco.net/
dir <- file.path("raw", "GEBCO_05_May_2024", 
                 "gebco_2023_n46.0_s32.0_w-80.0_e-64.0.tif")
bathy <- raster::raster(dir) 
plot(bathy)

#Add the country borders
#library(RColorBrewer)
#library(mapdata)
map("worldHires", col="grey90", border="grey50", 
    fill=TRUE, add=TRUE)
plot(bathy, xlim=c(-80,-64), ylim=c(32, 46),
     col = brewer.pal(9,"Blues"))

plot(EMstrat_tog_val1)
plot(EMstrat_b_valid["Region"])
map("worldHires", col="grey90", border="grey50", 
    fill=TRUE, add=TRUE)

EMstrat_b_valida <- as(EMstrat_b_valid, "Spatial") 
plot(EMstrat_b_valida["Region"])
map("worldHires", col="grey90", border="grey50", 
    fill=TRUE, add=TRUE)