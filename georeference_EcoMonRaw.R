###############################################################
###############################################################
#########             ECOMON ZP DATA      #####################
###############################################################
## by: Alexandra Cabanelas
###############################################################
## Adding regions & spatial information to raw EcoMon data from polygon 
## shapefile data
## Georeferencing EcoMon data

## ------------------------------------------ ##
#            Packages -----
## ------------------------------------------ ##

library(tidyverse) #v2.0.0
#library(rgeos) #now retired
#library(rgdal) #now retired
# can use sf/stars/terra instead 
library(sp) #v2.1.4 #deprecated?? check; run script without this loaded
library(sf) #1.0.15
library(terra) #1.7.71
library(ggOceanMaps)
library(ggspatial)
library(cowplot)

## ------------------------------------------ ##
#            Data -----
## ------------------------------------------ ##

###########
## -- BIO data
###########

# can download EcoMon data from 
#https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.nodc:0187513 
# NCEI Accession 0187513 v3.3 
 
eco <- read.csv(file.path("raw", "EcoMon_Plankton_Data_v3_8.csv"),
                header = TRUE)

# 289 columns; to make all columns viewable
#rstudioapi::writeRStudioPreference("data_viewer_max_columns", 1000L)

# creating separate day, month, year columns 
eco <- tidyr::separate(eco, date, c('day','month','year'), sep = "-", 
                       remove = FALSE)

# add numeric month 
eco$monthNum <- match(eco$month,month.abb)

#move numeric month column next to month name 
eco <- subset(eco, select=c(cruise_name:month, monthNum, year:lopame_100m3))

# year column is currently class character, change to class numeric 
eco$year <- as.numeric(eco$year)

#add 4 digit yr to year column (currently is 2 digit yr)
# if year is >50 then add 1900, if its <50 add 2000 (this won't work past year 2050..)
eco <- eco %>%
  mutate(year = ifelse(year >50, year +1900, year +2000))

# Need to turn abundance data into spatial points df 
#coordinates(eco) <- ~ lon + lat #sp package

####################

###########
## -- SHAPEFILES 
########### 

# The EcoMon data download comes with two shapefiles: EcomonStrata_v4 & EcomonStrata_v4b
# 

# visually (in ArcMap) the main difference I observe is that v4b contains 
#just NES relevant locations whereas v4 extends down to florida and includes
#more areas offshelf and to the north/northeast of Gulf of Maine
#P-town coast not included in v4b and in general v4 includes more coastal zones 

# There currently are 47 ECOMON strata used to randomly select plankton stations
#from Cape Hatteras, North Carolina, to Cape Sable, Nova Scotia. 
# These strata comprise 4 regions: Mid-Atlantic Bight, Southern New England, Georges Bank, and
#Gulf of Maine. 


# ------  EcomonStrata_v4 = 
# An additional 59 strata were created to encompass sampling from past programs 
#and potential future sampling work along the entire US east coast.
# These strata extend from Miami, Florida to the Scotian Shelf, and off the shelf edge
#out to 3000-m of depth.
# Naming of the strata = numeric 1 to 106, except for two strata that are split
#into two polygons. 
  # Strata 38 and 48 are split and the names were changed to distinguish E & W polygons.
    #381 = 38 east
    #382 = 38 west
    #481 = 48 east
    #482 = 48 west
# 108 total polygons.

# ------  EcomonStrata_v4b = 
# Naming of the strata = numeric 1 to 47, except for one stratum that is split into
#two polygons. 
  # Strata 38 is split and the name was changed to distinguish the E & W polygons.
    #381 = 38 east
    #382 = 38 west
# 48 total polygons.

EMstrat <- st_read(file.path("raw", "EcomonStrata_v4.shp")) #108 polygons
# v4 created 08JUN2012
# st_read from sf package
st_layers(file.path("raw", "EcomonStrata_v4.shp"))

EMstrat_b <- st_read(file.path("raw", "EcomonStrata_v4b.shp")) #48 polygons 
# v4b created 04JAN2016
st_layers(file.path("raw", "EcomonStrata_v4b.shp"))

# some polygons in the v4 shp are "not closed" - honestly not sure what this means as they look okay
#Points of LinearRing do not form a closed linestring
!st_is_valid(EMstrat)
plot(EMstrat[!st_is_valid(EMstrat), ])

# check validity of geometry 
which(!st_is_valid(EMstrat))
which(!st_is_valid(EMstrat_b))

# check the geometry type of objects
st_geometry_type(EMstrat)
st_geometry_type(EMstrat_b)

st_crs(EMstrat) #coordinate reference system is critical but not provided
st_crs(EMstrat_b)

# CRS WGS 84
EMstrat <- st_set_crs(EMstrat, 4326)
EMstrat_b <- st_set_crs(EMstrat_b, 4326)

st_crs(EMstrat) #coordinate reference system set to WGS84
st_crs(EMstrat_b)

st_bbox(EMstrat) #extent of our outline
st_bbox(EMstrat_b) 

# make an invalid geometry valid
EMstrat_valid <- st_make_valid(EMstrat)
EMstrat_b_valid <- st_make_valid(EMstrat_b)

## CHECK this
EMstrat_merged_int <- dplyr::intersect(EMstrat, EMstrat_b)
CHECKEMstrat_merged_int <- dplyr::intersect(EMstrat_valid, EMstrat_b_valid)

#tried: raster::intersect(EMstrat, EMstrat_b) &
#st_intersects(EMstrat_valid, EMstrat_b) but dont work
C2HECKEMstrat_merged_int <- st_join(EMstrat_valid, EMstrat_b_valid)
st_union(EMstrat_valid, EMstrat_b_valid)
st_intersection(EMstrat_valid, EMstrat_b_valid)
st_sym_difference(EMstrat_valid, EMstrat_b_valid)

which(!st_is_valid(EMstrat_merged_int))
EMstrat_merged_int <- st_make_valid(EMstrat_merged_int)

## ------------------------------------------ ##
#            Comparing shp1 & shp2  -----
## ------------------------------------------ ##

#plot EMstrat
plot(EMstrat_valid)
plot(EMstrat_valid["Region"])
plot(EMstrat_valid$geometry[EMstrat_valid$Region %in% c("SNE", "MAB")], 
     main = "Map of Regions SNE and MAB")
plot(EMstrat_valid$geometry[EMstrat_valid$Region %in% c("SNE", "MAB")], 
     col = ifelse(EMstrat_valid$Region %in% "SNE", "blue", "red"),
     main = "Map of Regions SNE and MAB")
legend("topright", legend = c("SNE", "MAB"), fill = c("blue", "red"))
plot(st_geometry(EMstrat_valid))
plot(st_geometry(EMstrat_valid), col = "#f2f2f2", bg = "skyblue")

#plot EMstrat_b
plot(EMstrat_b)
plot(EMstrat_b["Region"])
plot(EMstrat_b$geometry[EMstrat_b$Region %in% c("SNE", "MAB")], 
     col = ifelse(EMstrat_b$Region %in% "SNE", "blue", "red"),
     main = "Map of Regions SNE and MAB")
legend("topright", legend = c("SNE", "MAB"), fill = c("blue", "red"))
plot(st_geometry(EMstrat_b))
plot(st_geometry(EMstrat_b), col = "#f2f2f2", bg = "skyblue")
plot(EMstrat_b, graticule = st_crs(EMstrat_b), axes = TRUE)

###############################

EMstrat_b %>%
  ggplot() +
  geom_sf()
#  coord_sf()

EMstrat_b %>%
  ggplot() +
  geom_sf() +
  geom_point(data = eco, aes(x = lon, y = lat), 
             color = "red", size = 1, 
             alpha=0.1)

ggplot() + 
  geom_sf(data = EMstrat_valid, aes(fill = Region), size = 1.5) + 
  coord_sf()
ggplot() + 
  geom_sf(data = EMstrat_valid, aes(fill = Type), size = 1.5) + 
  coord_sf()

NES_shp1 <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, Region %in% c("MAB", "SNE", "GOM", "GB")), 
          aes(fill = Type), size = 1.5) + 
  coord_sf()

###############################
ggplot() + 
  geom_sf(data = EMstrat_merged_int, size = 1.5, color = "black", fill = "cyan1") + 
  coord_sf()

NES_shp2 <- ggplot() + 
  geom_sf(data = EMstrat_merged_int, aes(fill = Type), size = 1.5) + 
  coord_sf() #same as plotting EMstrat_b

plot_grid(NES_shp1,NES_shp2)

###############################
types_NES_shp1 <- unique(EMstrat_valid$Type)
types_NES_shp2 <- unique(EMstrat_merged_int$Type)

# Find "Type" values that differ between the two objects
diff_types <- setdiff(types_NES_shp1, types_NES_shp2)

# Filter geometries for the differing "Type" values in each object
NES_shp1_diff <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, Type %in% diff_types), aes(fill = Type), size = 1.5) + 
  coord_sf()

NES_shp2_diff <- ggplot() + 
  geom_sf(data = filter(EMstrat_merged_int, Type %in% diff_types), aes(fill = Type), size = 1.5) + 
  coord_sf()

# Plot the differing "Type" values
plot_grid(NES_shp1_diff, NES_shp2_diff)

###############################

Sta_NES_shp1 <- unique(EMstrat_valid$NumofSta)
Sta_NES_shp2 <- unique(EMstrat_merged_int$NumofSta)

# Find "Type" values that differ between the two objects
diff_Sta <- setdiff(Sta_NES_shp1, Sta_NES_shp2)

# Filter geometries for the differing "Type" values in each object
NES_shp1_diff_Sta <- ggplot() + 
  geom_sf(data = filter(EMstrat_valid, NumofSta %in% diff_Sta), 
          aes(fill = NumofSta), size = 1.5) + 
  coord_sf()

NES_shp2_diff_Sta <- ggplot() + 
  geom_sf(data = filter(EMstrat_merged_int, NumofSta %in% diff_Sta), 
          aes(fill = NumofSta), size = 1.5) + 
  coord_sf()

# Plot the differing "Type" values
plot_grid(NES_shp1_diff_Sta, NES_shp2_diff_Sta)


## ------------------------------------------ ##
#         Merging bio EcoMon + geo/shp  -----
## ------------------------------------------ ##
# Need to add the regions + other spatial information to the EcoMon data based 
#on lat and lon 
checkh <- st_join(eco_sf1, C2HECKEMstrat_merged_int)
#should try merging them separately and together

EMstrat_merged_int1 <- st_as_sf(EMstrat_merged_int)
eco_sf1 <- st_as_sf(eco, coords = c("lon", "lat"), 
                    crs = st_crs(EMstrat_merged_int))
joined_data <- st_join(eco_sf1, EMstrat_merged_int1)

coordinates <- st_coordinates(joined_data)

# Convert the coordinates to a data frame
coordinates_df <- as.data.frame(coordinates)

# Rename the columns
names(coordinates_df) <- c("lon", "lat")

# Combine the coordinates with other columns from joined_data
joined_data <- cbind(joined_data, coordinates_df)

joined_data <- joined_data %>%
  mutate(Region = case_when(
    is.na(Region) ~ "Outside",
    TRUE ~ Region
  ))

# maybe should end up with columns: 
# "region" "strata_47" "strata_46" "strata_26" 

plot(joined_data)

# 
MAB <- joined_data %>%
  filter(Region == "MAB")
plot(MAB)
GOM <- joined_data %>%
  filter(Region == "GOM")
plot(GOM)

ggplot() + 
  geom_sf(data = GOM, aes(color = Type), size = 1.5) + 
  coord_sf()

## ------------------------------------------ ##
#              ggOceanMaps  -----
## ------------------------------------------ ##

basemap(limits = c(-80, -64, 32, 46)) +
  ggspatial::geom_spatial_point(data = MAB, aes(x = lon, y = lat, color = "Area"))

basemap(limits = c(-80, -64, 32, 46),
        bathymetry = T,
        bathy.style = "rcb") +
  ggspatial::geom_spatial_point(data = joined_data, 
                                aes(x = lon, y = lat, color = "Region"))
  










eco_sf <- st_as_sf(eco, coords = c("lon", "lat"), crs = st_crs(EMstrat_merged_int))
#joined_data <- st_join(eco_sf, EMstrat_merged_int)
#intersection <- st_intersection(eco_sf, EMstrat_merged_int)


eco_sf1 <- st_as_sf(eco, coords = c("lon", "lat"))
st_crs(eco_sf1) <- st_crs(EMstrat_merged_int)
# ST join and st intersection still not working 

sp::over(eco_sf, EMstrat_merged_int)
sp::over(eco, EMstrat_merged_int)

over(eco_sf1, EMstrat_merged_int[,"Region"])


# Need to turn abundance data into spatial points df 
coordinates(eco) <- ~ lon + lat

a.data <- over(eco, ecomap[,"Region"])
eco$Region <- a.data$Region
eco1 <- as.data.frame(eco)

#move region column 
eco1 <- subset(eco1, select=c(cruise_name, Region, station:lopame_100m3))

#write.csv(eco1, "output/EcoMon_Plankton_Data_v3_8_withREGION.csv", 
#          row.names = FALSE)

################################################################

# Add region type to df 
b.data <- over(eco, ecomap[,"Type"])
eco$type <- b.data$Type
eco2 <- as.data.frame(eco)

#move region & type columns 
eco2 <- subset(eco2, select=c(cruise_name, Region, type, station:lopame_100m3))

#write.csv(eco2, "output/EcoMon_Plankton_Data_v3_8_withRegionType.csv",
#          row.names = FALSE)
##### keeping all info from shapefile
c.data <- over(eco, ecomap)
eco$Name <- c.data$Name
eco$NumofPoly <- c.data$NumofPoly
eco$NumofSta <- c.data$NumofSta
eco$Region <- c.data$Region
eco$Area <- c.data$Area
eco$Type <- c.data$Type

eco1a <- as.data.frame(eco)

#move region & type columns 
eco1a <- subset(eco1a, select=c(cruise_name, season:Type, station:lopame_100m3))

#write.csv(eco1a, "output/EcoMon_Plankton_Data_v3_8_withALLSPF_INFO.csv",
#          row.names = FALSE)


## ------------------------------------------ ##
#            Data Citation -----
## ------------------------------------------ ##

#NOAA Fisheries Northeast Fisheries Science Center (2019). Zooplankton and 
    #ichthyoplankton abundance and distribution in the North Atlantic collected 
    #by the Ecosystem Monitoring (EcoMon) Project from 1977-02-13 to 2021-11-15 
    #(NCEI Accession 0187513). NOAA National Centers for Environmental Information. 
    #Dataset. https://www.ncei.noaa.gov/archive/accession/0187513. Accessed [01MAY2024].